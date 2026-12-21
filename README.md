# <img src="https://assets.synthesize.bio/logomark.png" style="width: 30px; height: 30px;" alt="Logomark"> rsynthbio

`rsynthbio` is an R package that provides a convenient interface to the [Synthesize Bio](https://www.synthesize.bio/) API, allowing users to generate realistic gene expression data based on specified biological conditions. This package enables researchers to easily access AI-generated transcriptomic data for various modalities, including bulk RNA-seq and single-cell RNA-seq.

To generate datasets without code, use our [web platform](https://app.synthesize.bio/datasets/).

[Get started](https://docs.synthesize.bio/rsynthbio/getting-started) | [Full R SDK docs](https://docs.synthesize.bio/rsynthbio)

For function-level reference, use R's built-in help (`?predict_query`, `help(package = "rsynthbio")`) or the [CRAN reference manual](https://CRAN.R-project.org/package=rsynthbio).

For questions, suggestions, and support, email us at [support@synthesize.bio](mailto:support@synthesize.bio).

## How to install

You can install `rsynthbio` from CRAN:

```r
install.packages("rsynthbio")
```

To install the development version from GitHub:

```r
remotes::install_github("synthesizebio/rsynthbio")
```

## Authentication

Set up your API token (obtain one at [app.synthesize.bio](https://app.synthesize.bio)):

```r
library(rsynthbio)

# Securely prompt for your token (recommended)
set_synthesize_token()

# Or store your token in the system keyring, so it persists across
# sessions. This needs the optional keyring package, installed once:
# install.packages("keyring")
set_synthesize_token(use_keyring = TRUE)

# Load from keyring in future sessions
load_synthesize_token_from_keyring()
```

## Quick start

```r
library(rsynthbio)

# See available models
list_models()

# Get an example query for bulk RNA-seq
query <- get_example_query(model_id = "gem-1-bulk")$example_query

# Generate synthetic expression data
result <- predict_query(query, model_id = "gem-1-bulk")

# Access the results
metadata <- result$metadata
expression <- result$expression
```

## Available models

| Model type                 | Bulk                                  | Single-cell                          | Description                                       |
| -------------------------- | ------------------------------------- | ------------------------------------ | ------------------------------------------------- |
| **Baseline**               | `gem-1-bulk`                          | `gem-1-sc`                           | Generate expression from metadata                 |
| **Reference conditioning** | `gem-1-bulk_reference-conditioning`   | `gem-1-sc_reference-conditioning`    | Generate expression anchored to a reference sample|
| **Metadata prediction**    | `gem-1-bulk_predict-metadata`         | `gem-1-sc_predict-metadata`          | Predict metadata from expression                  |

Only baseline models are available to all users. Check programmatically with `list_models()`. Contact us at [support@synthesize.bio](mailto:support@synthesize.bio) if you have any questions.

## Self-hosted models

Partners who run Synthesize models inside their own environment can point the
same client at a self-hosted container. Self-hosted mode sends a single
synchronous request and decodes the Apache Arrow IPC stream response into the
same data frames as the hosted path (no polling, no download URL). It requires
the optional `arrow` package and does not require an API key.

Self-hosted deployment is a model deployment option available within a
Synthesize Bio partnership. To learn more or request access, contact
[partnerships@synthesize.bio](mailto:partnerships@synthesize.bio).

```r
install.packages("arrow")

# Point each model at its own container once (per-model environment variables)
Sys.setenv(
  SYNTHESIZE_SELF_HOSTED = "1",
  SYNTHESIZE_API_BASE_URL__GEM_1_BULK = "https://gem-1-bulk.internal.example",
  SYNTHESIZE_API_BASE_URL__GEM_1_SC   = "https://gem-1-sc.internal.example"
)

query <- get_example_query("gem-1-bulk", self_hosted = TRUE)$example_query
result <- predict_query(query, model_id = "gem-1-bulk", self_hosted = TRUE)
result$expression
```

You can also pass `api_base_url` explicitly per call instead of using the
environment variables. Base-URL resolution precedence is: explicit
`api_base_url` -> per-model `SYNTHESIZE_API_BASE_URL__<MODEL>` -> global
`SYNTHESIZE_API_BASE_URL` -> production default. If the container is started
with authentication enabled, set `SYNTHESIZE_API_KEY` and the client will send
it as a bearer token. See the [Self-Hosted Models](https://docs.synthesize.bio/rsynthbio/self-hosted)
vignette for details.

## Documentation

For detailed usage and guides, see the [R SDK section of the Synthesize Bio docs](https://docs.synthesize.bio/rsynthbio):

- [Getting started](https://docs.synthesize.bio/rsynthbio/getting-started) — Installation, authentication, and overview
- [Available metadata](https://docs.synthesize.bio/rsynthbio/available-metadata) — Metadata fields you can query
- [Baseline models](https://docs.synthesize.bio/rsynthbio/models/baseline) — Generate expression from metadata
- [Reference conditioning](https://docs.synthesize.bio/rsynthbio/models/reference-conditioning) — Condition on real expression data
- [Metadata prediction](https://docs.synthesize.bio/rsynthbio/models/metadata-prediction) — Infer metadata from expression
- [Self-hosted models](https://docs.synthesize.bio/rsynthbio/self-hosted) — Run models in your own environment via Arrow streaming
- [Function reference](https://docs.synthesize.bio/rsynthbio/reference) — All exported functions

The legacy pkgdown site at `synthesizebio.github.io/rsynthbio` redirects to the
canonical docs above; see `docs-redirect/` and the `deploy-docs-redirect`
workflow for how those redirects are served.

## Authoring the Mintlify docs

The shared docs site at
[docs.synthesize.bio](https://docs.synthesize.bio) aggregates the R SDK
section directly from this repo into `/rsynthbio/...` — there is no
separate docs repo to update.

Authoring sources:

- Long-form pages: `vignettes/*.Rmd` (also shipped as R vignettes for offline
  `vignette(package = "rsynthbio")` browsing)
- Function reference: `man/*.Rd` (generated from `R/*.R` roxygen comments)
- Generation script: `scripts/generate_mintlify_docs.py`

Regenerate the Mintlify output in `docs-external/` after changing vignettes,
roxygen docs, or the package surface:

```bash
python3 scripts/generate_mintlify_docs.py
```

The generated pages are committed in `docs-external/` so changes are
reviewable in PRs.

## Rate limits

Free usage of Synthesize Bio is limited. If you exceed this limit, you'll receive an error message. To generate more samples, please contact us at [support@synthesize.bio](mailto:support@synthesize.bio).

## VERDICT models and trials

Sign in to [VERDICT API docs](https://verdict.synthesize.bio/app/api-docs/r)
for the R client guide, API keys, model calls, and trial workflows.
An approved VERDICT account is required.

## Hosted GEM-2 operations

Use `predict_query(..., model_id = "gem-2")` with a release supporting the
requested `operation`: `predict-expression`, `predict-expression-from-reference`,
`predict-metadata`, or `autoencode`. The server checks the release and modality.

```r
query <- list(
  operation = "predict-expression",
  inputs = list(modality = "bulk", items = list(list(
    metadata = list(
      sample_type = "primary tissue",
      library_layout = "PAIRED",
      library_selection = "cDNA",
      tissue = "liver",
      bioactive_entity_perturbations = list(list(smiles = "CCO")),
      gene_perturbations = list(), infection_perturbations = list()
    ),
    num_samples = 1,
    output_total = list(type = "custom", value = 8478)
  ))),
  options = list(seed = 42, sampling_strategy = "mean estimation")
)
result <- rsynthbio::predict_query(query, model_id = "gem-2")
```

SMILES and direct ChEMBL IDs require an enabled molecule release. Replace
`list(smiles = "CCO")` with `list(entity_ontology_id = "CHEMBL3261331")` to use
an ID. Supply exactly one of `entity`, `entity_ontology_id`, or `smiles` per
molecule; `entity` retains the supported-name lookup. The optional request field
`release` selects an explicit release for candidate testing.

Expression results contain `expression`, `metadata`, and `latents` data frames.
Metadata prediction returns predicted `metadata`, `classifier_probs`, and
`latents` with an `encoded` list column. It does not generate expression counts,
so `expression` has one row per result and zero columns. Reconstruction
(`autoencode`) retains counts and adds a `provenance` data frame with each row's
`model_release_id` and `vae_run_id`; `latents` has zero columns. Missing sample
metadata retains row alignment. Existing GEM-2 compatibility model names also
use these formats. `raw_response = TRUE` returns the original response unchanged.


## Trial Import (preview)

```r
client <- rsynthbio::verdict_client() # VERDICT_API_KEY, optionally VERDICT_API_BASE_URL
proposal <- client$import_trial(nct_id = "NCT01945775")
# Or: proposal <- client$import_trial(document = "protocol.pdf")
print(proposal$metadata$fields)
```

Use an API-enabled VERDICT deployment with Trial Import support. Imports accept exactly one NCT ID or local PDF/DOCX/TXT file, up to 5 MiB, and return an editable form draft plus provenance and review metadata. They do not submit an analysis. Review flagged fields before constructing a workflow input; the draft is not itself a workflow request. The import timeout defaults to 210 seconds. Extraction errors raise the normal API error even when the streamed response has HTTP 200. Retrying starts fresh extraction, so save successful proposals locally.

See the [VERDICT Trial Import guide](https://verdict.synthesize.bio/app/api-docs/trial-import) for review semantics and limits. These helpers are on the `app-2924-trial-import` development branch and are not yet a published release.

## Trial designs (preview)

Build, inspect and edit a VERDICT trial design in R, then review and run it.
Nothing contacts the API until `$review()` or `$run()`.

```r
library(rsynthbio)

trial_vocabulary()            # every allowed value, offline
trial_vocabulary("blinding")  # one field's values
trial_fields()                # every editable field, as a data frame

trial <- Trial$new("HCC phase 3")
trial$population$set_disease("hepatocellular carcinoma")
trial$edit(phase = "phase 3", allocation = "randomized", blinding = "open label", min_age = 18)
trial$arms$add("Durvalumab", type = "experimental", treatments = "durvalumab")
trial$arms$add("Sorafenib", type = "active comparator", treatments = "sorafenib")
trial$endpoints$add("Overall survival", family = "overall_survival",
  effect_measure = "hazard ratio", hypothesis = "superiority")
trial                         # prints the design

client <- verdict_client()
trial$review(client)                                  # what will run; runs nothing
result <- trial$run(client, idempotency_key = "hcc-phase3-v1")
result                                                # headline numbers
result$efficacy$table                                 # readable data frames
result$safety$table
result$biology$table

# Variations: every combination, submitted together and compared side by side
sizes <- trial$vary(enrollment = c(200, 600, 1200))
sizes$review(client)
sizes$run(client, idempotency_prefix = "hcc-size")$table

# Screen drugs: one variant per drug swapped into an arm
drugs <- trial$screen("Durvalumab", c("durvalumab", "atezolizumab", "nivolumab"))
drugs$run(client, idempotency_prefix = "hcc-screen")$table
```

Start from an import with `trial_from_import(client$import_trial(nct_id = ...))`,
or save and reload a design with `trial$save(path)` / `load_trial_design(path)`.
Arms, endpoints, comparisons and treatments each support `add()`, `remove()`,
`edit()`, `list()`, `names()` and `get()` by name or 1-based position;
comparisons are found as `"A vs B"`. Values are matched forgivingly ("phase 3",
"double", "placebo"); an unknown value raises a `trial_design_error` listing the
allowed ones, and a failed edit changes nothing. Analyses the deployed models
cannot score are skipped and named in the review instead of refusing the run;
Toxicity is skipped when the release needs a safety query and none was given.
Reuse an idempotency key to recover the same run. Sample size is
`details$enrollment` (participants across all arms), so `vary(enrollment = ...)`
sweeps it; `screen()` keeps the replaced treatment's role and timing and clears
its dose. The lower-level client methods are `client$trial_catalog()`,
`client$trial_schema()`, `client$prepare_trial_design()` and
`client$run_trial_design()`.
