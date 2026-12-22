# AGENTS.md: rsynthbio

Instructions for AI coding agents and AI reviewers (Claude, Copilot, Gemini,
Cursor) working in this repository. Humans should follow them too. When this
file and another guide disagree, this file wins.

rsynthbio is the R client for the Synthesize Bio API, and it is published on
CRAN. Its Python twin is `pysynthbio`, and the two must behave the same.

## Before you open a PR

Run these from the repo root. All of them must pass with no new warnings or
notes:

```r
devtools::document()   # regenerates man/ and NAMESPACE; commit the result
devtools::test()
devtools::check(args = "--as-cran")
```

CI also runs the style and docs checks (`.github/workflows/lint.yaml`). They
need lintr, at the version pinned in that workflow
(`remotes::install_version("lintr", "3.2.0")`). Run them locally with:

```sh
Rscript -e 'lintr::lint_package()'  # must report no lints
Rscript scripts/check_docs.R  # exports need @return and @examples
```

Files listed under `exclusions` in `.lintr` had lints before this check existed
and are skipped. Still follow the style rules in the lines you touch there, and
take a file off the list once it is clean. Do not add files to that list or
names to `scripts/exports-without-docs.txt`; remove them as you document those
exports.

Then check that `git status` shows no stray files.

## Scope and size

- Make one change per PR. Large PRs are fine when they are one coherent
  change, but the description must say what changed, why, the approach you
  took and how you tested it.
- Agent-authored PRs over about 400 changed lines, not counting generated
  files (`man/`, `docs-external/`), need an issue with a short design note
  first. Split them into PRs that can be reviewed one at a time where you can.
- Do not refactor, reformat or rename code you were not asked to touch.
- Link the Linear or GitHub issue in the PR description.

## Style

- Follow the tidyverse style guide: `snake_case`, `<-` for assignment and
  2-space indents in new code. Some older files (for example
  `tests/testthat/helper-mocks.R`) use 4 spaces; match the file you are
  editing rather than reindenting it.
- Keep lines to 80 characters or fewer. This rule applies to new and edited
  lines, and it is not optional.
- Keep files focused. Do not let a file grow past about 600 lines or a
  function past about 60 lines; split them instead. `verdict_client()` and
  `R/verdict-trial-design.R` are examples of what not to repeat.
- Comment code only to explain *why* something is done, not to restate the
  code.

## Documentation

- Every exported function needs a roxygen block with `@param`, `@return`,
  `@examples` and `@export`. Wrap examples that call the API in
  `\dontrun{}`.
- Do not use `@noRd` or `@keywords internal` to skip documenting a function
  that users call.
- Internal helpers still need a short roxygen block ending in `@noRd`, so the
  next reader knows what they do.
- Never edit `man/` or `NAMESPACE` by hand. Run `devtools::document()`.
- If you change user-facing behavior, update the vignette or README that
  shows it, and regenerate `docs-external/` with
  `python3 scripts/generate_mintlify_docs.py`.

## Code rules

These rules come from real bugs and drift in this package.

- **HTTP:** send every request through `api_request()` in
  `R/api-request.R`, which builds headers, applies the timeout and raises
  `stop_api_error()`. Escape IDs in URLs with `url_escape()`. Do not add
  another copy of the request, status check and JSON parsing. Every request
  needs a timeout. (VERDICT's `send()` in `verdict_client()` is the one
  remaining exception, to be moved onto `api_request()`.)
- **Configuration:** read environment variables when a function runs, through
  `resolve_api_base_url()`, `resolve_self_hosted()` and `env_flag()`. Never
  read them in package top-level code, because that code runs at install
  time.
- **IDs and keys:** never build idempotency keys or other IDs with
  `sample()`, `runif()` or `set.seed()`. Doing so ties the key to the user's
  random seed and changes their random-number stream. Use a real UUID
  generator.
- **Models:** register model-specific output handling in
  `OUTPUT_TRANSFORMERS` (`R/output-transformers.R`). Do not hard-code model
  IDs or checkpoint hashes inside functions.
- **Returned data:** results must have a consistent shape across models. For
  example, a `sample_id` column appears exactly once.
- **Errors:** tell the user what went wrong and what to do next. Include the
  query ID whenever the server returned one, so the run can be recovered.
- **Dependencies:** put a package in `Imports` only if runtime code needs it.
  Otherwise use `Suggests` with `requireNamespace()`. Explain every new
  dependency in the PR.
- **Secrets:** never commit API keys or tokens, including in tests, examples
  or logs. Tests use `setup_mock_api_key()` from `helper-mocks.R`.

## Tests

- Every new exported function needs tests, and every bug fix needs a
  regression test that fails without the fix.
- Unit tests must not touch the network. Mock HTTP with
  `testthat::local_mocked_bindings(send_request = ...)` and
  `fake_response()` from `tests/testthat/helper-http.R`, not by stubbing
  httr functions. Use `mockery::stub()` and `tests/testthat/helper-mocks.R`
  for other internal functions.
- Tests that need live server responses should use fixtures in
  `tests/testthat/fixtures/`, recorded from a real response.
- Live API tests do not live in this repo. They were moved to the
  `api-integration-tests` repository; do not add them back here.
- If a change touches request building, response parsing or a transformer,
  run the relevant `api-integration-tests` suite, or call the live API once
  with `SYNTHESIZE_API_KEY` set. Paste the command and a short piece of its
  output under "How Has This Been Tested?" in the PR. A PR without this is not
  ready for review.

## Keeping R and Python in sync

- Any change to the API contract (request fields, response parsing, model
  IDs, environment variable names) must be made in `pysynthbio` too. Open the
  matching PR there and link the two.
- Keep names and defaults the same in both clients unless the PR explains why
  they differ.

## Versions and releases

- A user-facing change adds a `NEWS.md` entry in the same PR, under the
  `# rsynthbio (development version)` heading at the top (add the heading if
  it is missing). Do not bump `Version` in `DESCRIPTION`: `main` matches the
  latest CRAN release, and the version is bumped once, when a release is
  cut, which also renames that heading.
- Do not change release workflows, `cran-comments.md` or `CRAN-SUBMISSION`
  unless the task is the release itself. A human merges those PRs.
- See `.github/RELEASE_PROCESS.md`.

## GitHub Actions

- Pin third-party actions to a full commit SHA, with the version in a comment.
- Declare `permissions:` explicitly, with the fewest permissions that work.
- Never put `${{ inputs.* }}`, `${{ github.event.* }}` or other user-supplied
  values directly in a `run:` script. Pass them through `env:` instead.
- Do not pass secrets to jobs that do not use them.

## Do not

- Commit scratch or build output: plots, `.Rcheck/`, `*.tar.gz`, caches.
  Generated documentation is the exception: `man/`, `NAMESPACE` and
  `docs-external/` must be regenerated and committed with the change.
- Delete or skip a failing test to make CI pass.
- Silence warnings with `suppressWarnings()` or check notes with
  `.Rbuildignore` without saying why in the PR.
- Delete the PR template checklist or leave items silently unchecked. Check
  what you did, and mark items that do not apply as "N/A" with a short
  reason.
