# rsynthbio (development version)

- Every API request now goes through one internal helper, so all endpoints
  handle headers, timeouts and errors the same way.
- HTTP errors now have class `synthesize_api_error` and carry `status_code`
  and `response_body`. Validation errors (400 and 422) from `list_models()`,
  `get_example_query()` and the status endpoint are now shown readably, as
  they already were for predictions.
- Status-check errors name the model query ID, so a run can be recovered,
  and carry it as `model_query_id`, including for validation errors.
- Model IDs are now escaped in request URLs, and "." or ".." as an ID
  is refused, since escaping would leave it free to change the endpoint.
- Errors from fetching results now read "Download URL request failed ..."
  instead of "Download URL fetch failed ...", and network errors there read
  "Download URL request failed due to a network issue ..." instead of
  "Failed to fetch download URL due to a network issue ...".
- The missing-API-key error now names both fixes: set
  `SYNTHESIZE_API_KEY` or call `set_synthesize_token()`.
- `keyring` moved from Imports to Suggests. It is only needed for
  `set_synthesize_token(use_keyring = TRUE)` and the other keyring helpers,
  which already ask you to install it when it is missing.
- The package Description now covers VERDICT virtual trials and no longer
  mentions microarray data.
- VERDICT idempotency keys are now real random UUIDs from `uuid`. Before,
  they came from R's random-number generator, so `set.seed()` made every run
  reuse the same key, and making a key moved the user's random stream on.
  Adds uuid to Imports.
- `SYNTHESIZE_API_BASE_URL__<MODEL>` now also applies to the
  `*_condition-on-sample-ids` model variants, as it does for the other
  variants.
- Results now have exactly one `sample_id` column for every model. Baseline
  results no longer duplicate a `sample_id` sent by the server (as
  `sample_id.1`), and GEM-1 metadata predictions now include one.
  `sample_id` is always the first column. If your code read `sample_id.1`,
  read `sample_id` instead; if it selected GEM-1 metadata-prediction columns
  by position, select them by name.

# rsynthbio 4.3.0

- New `verdict_client()` for Synthesize Bio's VERDICT service: run single
  GEM-2, Safety and Outcome model calls or complete virtual trials, and
  recover a run with its idempotency key.
- New Trial API (`Trial`, `TrialSet`, `Treatment`) to build, import, edit,
  review and vary trial designs. `client$import_trial()` proposes a design from
  a ClinicalTrials.gov ID or a protocol document, and `trial_from_import()` opens
  it as a `Trial`. Results read as data frames and plots, and
  `load_trial_result()` reopens a saved result offline.
- Adds R6 to Imports and IRdisplay to Suggests.

# rsynthbio 4.2.3

- Format hosted GEM-2 baseline, reference-based expression, metadata prediction
  and reconstruction results through the standard prediction client.
- Preserve nested metadata, classifier labels/probabilities and full numeric
  precision when reading prediction results.
- Keep requested input/output column order and missing values aligned.

# rsynthbio 4.2.2

- Updated the maintainer to Alex David <alex@synthesize.bio>, retaining
  Synthesize Bio as an author.

# rsynthbio 4.2.1

- Hosted prediction HTTP 400/422 errors now expose `status_code`, `response_body` and
  `response_json` on a catchable `synthesize_validation_error` condition.
  Structured field corrections display one path and message per line; legacy
  response text and nonvalidation HTTP errors retain their existing behavior.

# rsynthbio 4.2.0

## New Features

- Added self-hosted model support: `predict_query()` and `get_example_query()`
  gain a `self_hosted` argument (also resolved from the `SYNTHESIZE_SELF_HOSTED`
  environment variable). When enabled, the client sends a single synchronous
  request to a partner-hosted model container and decodes the Apache Arrow IPC
  stream response into the same data frames as the production path (no polling,
  no download URL). Requires the optional `arrow` package; no API key is
  required (one is only sent when `SYNTHESIZE_API_KEY` is set).
- Added per-model base-URL resolution: set `SYNTHESIZE_API_BASE_URL__<MODEL>`
  (e.g. `SYNTHESIZE_API_BASE_URL__GEM_1_BULK`) to point each model at its own
  self-hosted container once and omit `api_base_url` on every call. Resolution
  precedence is: explicit `api_base_url` -> per-model variable -> global
  `SYNTHESIZE_API_BASE_URL` -> production default.
- Self-hosted predictions use a longer 600s request timeout to accommodate
  large sample counts on partner GPU hosts.

# rsynthbio 4.1.0

## Breaking Changes

- `predict_query()` now raises an error when called with a `model_id` that has no registered output transformer. Pass `raw_response = TRUE` to get the unformatted JSON response.
- Metadata prediction models (`gem-1-bulk_predict-metadata`, `gem-1-sc_predict-metadata`) now return a named list with `metadata`, `latents`, `classifier_probs`, and `expression` data.frames instead of the raw outputs list.

## New Features

- Added output transformer for `gem-1-bulk_predict-metadata` and `gem-1-sc_predict-metadata` that converts results to data.frames.
- Added output transformer for `gem-1-bulk_condition-on-sample-ids`.
