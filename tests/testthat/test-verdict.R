test_that("VERDICT rejects plaintext credentials and does not change Platform defaults", {
  expect_error(verdict_client("key", "http://example.org"), "HTTPS")
  expect_error(verdict_client("key", "https://user:password@example.org"), "HTTPS")
  expect_error(verdict_client(""), "VERDICT API key")
  expect_true(is.function(verdict_client("key")$predict))
})

test_that("VERDICT rejects malformed success responses and unusable submission keys", {
  reply <- structure(list(url = "https://verdict.synthesize.bio/api/v1/models", status_code = 200L, headers = list(`content-type` = "text/plain"),
    content = charToRaw("upstream unavailable")), class = "response")
  mockery::stub(verdict_client, "httr::VERB", function(...) reply)
  client <- verdict_client("key")
  failure <- tryCatch(client$result("saved-id"), verdict_api_error = function(e) e)
  expect_s3_class(failure, "verdict_api_error")
  expect_identical(failure$details$body, "upstream unavailable")
  reply$status_code <- 502L
  failure <- tryCatch(client$models(), verdict_api_error = function(e) e)
  expect_identical(failure$status_code, 502L)
  expect_identical(failure$details$body, "upstream unavailable")
  for (key in list(NULL, NA_character_, "", "  ", c("a", "b"))) {
    expect_error(client$predict("safety", "predict", list(), key), "idempotency_key")
    expect_error(client$submit_workflow(list(), key), "idempotency_key")
  }
})

test_that("VERDICT preserves model JSON and structured validation errors", {
  reply <- structure(list(url = "https://verdict.synthesize.bio/api/v1/models", status_code = 200L, headers = list(`content-type` = "application/json"),
    content = charToRaw('{"result":{"unsupported":true,"release":"pilot"}}')),
    class = "response")
  mockery::stub(verdict_client, "httr::VERB", function(...) reply)
  client <- verdict_client("key")
  expect_true(client$models()$result$unsupported)
  expect_identical(client$result("saved-id")$result$release, "pilot")
  reply$status_code <- 422L
  failure <- tryCatch(client$models(), verdict_api_error = function(e) e)
  expect_s3_class(failure, "verdict_api_error")
  expect_identical(failure$status_code, 422L)
  expect_true(failure$details$result$unsupported)
})

test_that("VERDICT sends the API contract with credentials and redirect protection", {
  calls <- list()
  reply <- structure(list(url = "https://verdict.synthesize.bio", status_code = 200L,
    headers = list(`content-type` = "application/json"), content = charToRaw("{}")), class = "response")
  mockery::stub(verdict_client, "httr::VERB", function(verb, url, ...) {
    calls[[length(calls) + 1L]] <<- list(verb = verb, url = url, args = list(...))
    reply
  })
  client <- verdict_client("vdt_test")
  input <- list(inputs = list(list(name = "example", max_age_years = NULL,
    value = 0.123456789012345, source_ids = list("source"), empty = list())))
  client$predict("safety", "predict_adverse_event_incidence", input, "model-1")
  client$submit_workflow(input, "trial-1")
  client$models()
  client$example("gem-2", "autoencode")
  expect_identical(vapply(calls, `[[`, "", "verb"), c("POST", "POST", "GET", "GET"))
  expect_identical(vapply(calls, `[[`, "", "url"), paste0("https://verdict.synthesize.bio/api/v1/",
    c("models/safety/predict", "workflows", "models", "models/gem-2/example-query?operation=autoencode")))
  expect_identical(jsonlite::fromJSON(calls[[1]]$args$body, simplifyVector = FALSE),
    list(operation = "predict_adverse_event_incidence", input = input))
  expect_identical(calls[[1]]$args[[1]]$headers[["Idempotency-Key"]], "model-1")
  expect_identical(jsonlite::fromJSON(calls[[2]]$args$body, simplifyVector = FALSE),
    list(input = input, idempotencyKey = "trial-1"))
  for (call in calls[1:2]) {
    expect_identical(call$args$encode, "raw")
    expect_identical(call$args[[1]]$headers[["Content-Type"]], "application/json")
  }
  for (call in calls) {
    expect_identical(call$args[[1]]$headers[["Authorization"]], "Bearer vdt_test")
    expect_identical(call$args[[3]]$options$followlocation, 0L)
  }
})

test_that("VERDICT polling resumes saved IDs and caps waits at the deadline", {
  clock <- 0
  sleeps <- numeric()
  statuses <- c("queued", "running", "complete")
  index <- 0L
  urls <- character()
  mockery::stub(verdict_client, "proc.time", function() c(elapsed = clock))
  mockery::stub(verdict_client, "Sys.sleep", function(seconds) {
    sleeps <<- c(sleeps, seconds)
    clock <<- clock + seconds
  })
  mockery::stub(verdict_client, "httr::VERB", function(verb, url, ...) {
    expect_identical(verb, "GET")
    urls <<- c(urls, url)
    index <<- index + 1L
    status <- statuses[[min(index, length(statuses))]]
    structure(list(url = url, status_code = 200L, headers = list(`content-type` = "application/json"),
      content = charToRaw(paste0('{"status":"', status, '"}'))), class = "response")
  })
  client <- verdict_client("key")
  expect_identical(client$wait("saved-id")$status, "complete")
  expect_identical(sleeps, c(5, 5))
  statuses <- "failed"
  expect_identical(client$wait("saved-id")$status, "failed")
  statuses <- "running"
  sleeps <- numeric()
  polls_before <- length(urls)
  expect_error(client$wait("saved-id", timeout = 2, interval = 5), "resume polling")
  expect_identical(sleeps, 2)
  expect_length(urls, polls_before + 1L)
  statuses <- "complete"
  expect_identical(client$wait("saved-id")$status, "complete")
  expect_true(all(urls == "https://verdict.synthesize.bio/api/v1/runs/saved-id"))
  expect_error(client$wait("saved-id", timeout = 0), "positive")
  expect_error(client$wait("saved-id", interval = 0), "positive")
})

test_that("Trial imports preserve review metadata and streamed errors", {
  calls <- list()
  reply <- structure(list(url = "https://verdict.synthesize.bio", status_code = 200L,
    headers = list(`content-type` = "application/json"),
    content = charToRaw(' {"result":{"draft":{"source":"custom"},"metadata":{"fields":[{"needsReview":true}]}}}')), class = "response")
  mockery::stub(verdict_client, "httr::VERB", function(verb, url, ...) {
    calls[[length(calls) + 1L]] <<- list(verb = verb, url = url, args = list(...))
    reply
  })
  client <- verdict_client("key")
  expect_error(client$import_trial(), "exactly one")
  expect_error(client$import_trial(nct_id = "id", document = "protocol.txt"), "exactly one")
  expect_error(client$import_trial(nct_id = ""), "nonblank")
  expect_length(calls, 0L)
  imported <- client$import_trial(nct_id = "NCT01945775")
  expect_true(imported$metadata$fields[[1]]$needsReview)
  expect_identical(calls[[1]]$args$body, list(nctId = "NCT01945775"))
  expect_identical(calls[[1]]$args$encode, "multipart")
  expect_identical(calls[[1]]$args[[2]]$options$timeout_ms, 210000)
  expect_identical(calls[[1]]$args[[3]]$options$followlocation, 0L)
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  writeLines("A randomized study in adults with cancer.", path)
  client$import_trial(document = path)
  expect_s3_class(calls[[2]]$args$body$document, "form_file")
  expect_identical(calls[[2]]$url, "https://verdict.synthesize.bio/api/v1/trials/import")
  reply$content <- charToRaw(' {"error":"Extraction unavailable"}')
  failure <- tryCatch(client$import_trial(nct_id = "NCT01945775"), verdict_api_error = function(e) e)
  expect_s3_class(failure, "verdict_api_error")
  expect_identical(failure$status_code, 200L)
  expect_identical(failure$details$error, "Extraction unavailable")
  expect_match(conditionMessage(failure), "Extraction unavailable")
})

test_that("polling caps HTTP requests and retains run IDs on deadline expiry", {
  clock <- 0
  budgets <- numeric()
  mode <- "deadline"
  mockery::stub(verdict_client, "proc.time", function() c(elapsed = clock))
  mockery::stub(verdict_client, "httr::VERB", function(verb, url, ...) {
    budgets <<- c(budgets, list(...)[[2]]$options$timeout_ms)
    if (mode == "deadline") clock <<- clock + 2
    stop(structure(list(message = "transport failed", call = NULL),
      class = c("curl_error_operation_timedout", "curl_error", "error", "condition")))
  })
  client <- verdict_client("key")
  failure <- tryCatch(client$wait("saved-id", timeout = 2), error = identity)
  expect_identical(budgets, 2000)
  expect_s3_class(failure, "verdict_trial_timeout")
  expect_identical(failure$run_id, "saved-id")
  mode <- "early"
  shorter <- verdict_client("key", timeout = 1)
  expect_error(shorter$wait("saved-id", timeout = 10), class = "curl_error_operation_timedout")
  expect_identical(tail(budgets, 1), 1000)
})

test_that("generated idempotency keys ignore and preserve the random seed", {
  set.seed(42)
  first <- rsynthbio:::.verdict_random_key()
  set.seed(42)
  second <- rsynthbio:::.verdict_random_key()
  expect_false(identical(first, second))
  expect_match(
    first,
    "^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$"
  )

  set.seed(7)
  before <- .Random.seed
  rsynthbio:::.verdict_random_key()
  expect_identical(.Random.seed, before)
})

test_that("VERDICT dot-segment errors name the kind of ID", {
  # Like httr::VERB(), read the URL before sending: R evaluates arguments
  # lazily, so a mock that ignored it would never build the path.
  sent <- 0
  verb <- function(verb, url, ...) {
    force(url)
    sent <<- sent + 1
    stop("network should not be reached")
  }
  mockery::stub(verdict_client, "httr::VERB", verb)
  client <- verdict_client("key")

  expect_error(client$run(".."), "not a valid run ID. Use the run ID")
  expect_error(client$result("."), "not a valid run ID")
  expect_error(
    client$example(".."), "not a valid VERDICT model ID. .*client\\$models"
  )
  expect_equal(sent, 0)
})
