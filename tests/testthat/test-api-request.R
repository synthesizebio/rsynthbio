# Capture the arguments each send_request() call receives.
recording_verb <- function(response) {
  calls <- list()
  verb <- function(method, url, ...) {
    args <- list(...)
    config <- Reduce(c, Filter(function(x) inherits(x, "request"), args))
    calls[[length(calls) + 1]] <<- list(
      method = method, url = url, headers = config$headers, body = args$body
    )
    response
  }
  list(verb = verb, calls = function() calls)
}

test_that("hosted requests send the API key and JSON headers", {
  original <- setup_mock_api_key("test-key")
  on.exit(restore_api_key(original))
  rec <- recording_verb(fake_response(200, '{"modelQueryId": "q1"}'))
  fn <- rsynthbio:::start_model_query
  local_mocked_bindings(send_request = rec$verb)

  expect_equal(fn("https://api", "gem-1-bulk", list(a = 1)), "q1")
  call <- rec$calls()[[1]]
  expect_equal(call$method, "POST")
  expect_equal(call$url, "https://api/api/models/gem-1-bulk/predict")
  expect_equal(call$headers[["Authorization"]], "Bearer test-key")
  expect_equal(call$headers[["Content-Type"]], "application/json")
  expect_equal(as.character(call$body), '{"a":1}')
})

test_that("signed download URLs get no Authorization header", {
  original <- setup_mock_api_key("test-key")
  on.exit(restore_api_key(original))
  rec <- recording_verb(fake_response(200, '{"ok": true}'))
  fn <- rsynthbio:::get_json
  local_mocked_bindings(send_request = rec$verb)

  fn("https://signed.example/data.json")
  expect_false("Authorization" %in% names(rec$calls()[[1]]$headers))
})

test_that("self-hosted requests send a key only when one is set", {
  original <- Sys.getenv("SYNTHESIZE_API_KEY")
  Sys.unsetenv("SYNTHESIZE_API_KEY")
  on.exit(restore_api_key(original))
  rec <- recording_verb(fake_response(200, "[]"))
  fn <- rsynthbio:::make_api_request
  local_mocked_bindings(send_request = rec$verb)

  fn("https://host/api/models", "List models", self_hosted = TRUE)
  expect_false("Authorization" %in% names(rec$calls()[[1]]$headers))
})

test_that("a missing key stops before any request is sent", {
  original <- Sys.getenv("SYNTHESIZE_API_KEY")
  Sys.unsetenv("SYNTHESIZE_API_KEY")
  on.exit(restore_api_key(original))
  verb <- mockery::mock(stop("network should not be reached"))
  fn <- rsynthbio:::start_model_query
  local_mocked_bindings(send_request = verb)

  expect_error(fn("https://api", "gem-1-bulk", list()), "set your API key")
  mockery::expect_called(verb, 0)
})

test_that("model IDs are escaped in request URLs", {
  original <- setup_mock_api_key()
  on.exit(restore_api_key(original))
  rec <- recording_verb(fake_response(200, "{}"))
  fn <- get_example_query
  local_mocked_bindings(send_request = rec$verb)

  fn("gem/../x", api_base_url = "https://api")
  expect_equal(
    rec$calls()[[1]]$url, "https://api/api/models/gem%2F..%2Fx/example-query"
  )
})

test_that("dot-segment IDs are refused before any request is sent", {
  original <- setup_mock_api_key()
  on.exit(restore_api_key(original))
  verb <- mockery::mock(fake_response(200, "{}"))
  local_mocked_bindings(send_request = verb)

  expect_error(url_escape("."), "not a valid model ID")
  expect_error(url_escape(".."), "not a valid model ID")
  expect_error(
    get_example_query("..", api_base_url = "https://api"),
    "not a valid model ID"
  )
  mockery::expect_called(verb, 0)

  expect_equal(url_escape("..", path_segment = FALSE), "..")
  expect_equal(url_escape("..."), "...")
})

test_that("every endpoint raises synthesize_api_error with the response", {
  original <- setup_mock_api_key()
  on.exit(restore_api_key(original))
  fn <- list_models
  local_mocked_bindings(
    send_request = function(...) fake_response(503, "Unavailable")
  )

  error <- tryCatch(fn(api_base_url = "https://api"),
    synthesize_api_error = identity
  )
  expect_s3_class(error, "synthesize_api_error")
  expect_identical(error$status_code, 503)
  expect_identical(error$response_body, "Unavailable")
  expect_match(
    conditionMessage(error), "List models request failed with status 503"
  )
})

test_that("validation errors are readable outside predict too", {
  original <- setup_mock_api_key()
  on.exit(restore_api_key(original))
  body <- '{"errors": [{"path": "model_id", "message": "Unknown model."}]}'
  fn <- get_example_query
  local_mocked_bindings(
    send_request = function(...) fake_response(422L, body)
  )

  error <- tryCatch(fn("nope", api_base_url = "https://api"),
    synthesize_validation_error = identity
  )
  expect_s3_class(error, "synthesize_api_error")
  expect_identical(
    conditionMessage(error),
    "Invalid request (422):\n- model_id: Unknown model."
  )
})

test_that("status errors name the model query so it can be recovered", {
  original <- setup_mock_api_key()
  on.exit(restore_api_key(original))
  fn <- rsynthbio:::poll_model_query
  local_mocked_bindings(
    send_request = function(...) fake_response(500, "boom")
  )

  expect_error(
    fn("https://api", "query-123", poll_interval = 1, timeout_seconds = 1),
    "Status \\(model query query-123\\) request failed with status 500"
  )
})

test_that("structured status errors keep the model query ID", {
  original <- setup_mock_api_key()
  on.exit(restore_api_key(original))
  body <- paste0(
    '{"error": "Invalid request", ',
    '"errors": [{"path": "status", "message": "Unknown query."}]}'
  )
  local_mocked_bindings(
    send_request = function(...) fake_response(422L, body)
  )

  error <- tryCatch(
    rsynthbio:::poll_model_query(
      "https://api", "query-123", poll_interval = 1, timeout_seconds = 1
    ),
    synthesize_validation_error = identity
  )
  expect_identical(error$model_query_id, "query-123")
  expect_identical(
    conditionMessage(error),
    paste(
      "Invalid request (422):", "- status: Unknown query.",
      "Model query ID: query-123",
      sep = "\n"
    )
  )

  local_mocked_bindings(
    send_request = function(...) fake_response(500, "boom")
  )
  error <- tryCatch(
    rsynthbio:::poll_model_query(
      "https://api", "query-123", poll_interval = 1, timeout_seconds = 1
    ),
    synthesize_api_error = identity
  )
  expect_identical(error$model_query_id, "query-123")
})
