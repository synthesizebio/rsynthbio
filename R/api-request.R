#' @title Send a Request to the Synthesize Bio API (Internal)
#' @description The one place the hosted and self-hosted clients send HTTP
#' requests. It checks for an API key, builds the headers, applies a timeout,
#' turns network failures and HTTP errors into errors that name the request,
#' and parses the response.
#' @param method HTTP method, such as "GET" or "POST".
#' @param url Full request URL.
#' @param context Short name of the request used in error messages, such as
#'   "List models". Messages read "<context> request failed ...".
#' @param body Optional R object, sent as a JSON request body.
#' @param auth Logical; FALSE sends no `Authorization` header and needs no key.
#'   Signed download URLs carry their own credentials.
#' @param self_hosted Logical; TRUE allows a request without an API key, for
#'   containers that run with authentication disabled. A key is still sent
#'   when one is set.
#' @param accept Value of the `Accept` header.
#' @param parse "json" to return the parsed JSON body, "raw" for its bytes.
#' @param timeout_seconds Request timeout in seconds.
#' @param model_query_id Optional model query ID the request is about. HTTP
#'   errors carry it, so the run can be recovered.
#' @return The parsed JSON body, or a raw vector when `parse = "raw"`.
#' @importFrom httr add_headers content status_code timeout
#' @importFrom jsonlite fromJSON toJSON
#' @noRd
api_request <- function(method, url, context, body = NULL, auth = TRUE,
                        self_hosted = FALSE, accept = "application/json",
                        parse = c("json", "raw"),
                        timeout_seconds = DEFAULT_TIMEOUT,
                        model_query_id = NULL) {
  parse <- match.arg(parse)
  if (auth && !self_hosted && !has_synthesize_token()) {
    stop("Please set your API key for Synthesize Bio: set the ",
      "SYNTHESIZE_API_KEY environment variable or call ",
      "set_synthesize_token().",
      call. = FALSE
    )
  }

  headers <- c(Accept = accept)
  if (!is.null(body)) {
    headers[["Content-Type"]] <- "application/json"
    body <- toJSON(body, auto_unbox = TRUE)
  }
  api_key <- Sys.getenv("SYNTHESIZE_API_KEY")
  if (auth && nzchar(api_key)) {
    headers[["Authorization"]] <- paste("Bearer", api_key)
  }

  response <- tryCatch(
    send_request(method, url,
      add_headers(.headers = headers),
      timeout(timeout_seconds),
      body = body
    ),
    error = function(e) {
      stop(context, " request failed due to a network issue: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
  if (status_code(response) >= 400) {
    stop_api_error(response, context, model_query_id = model_query_id)
  }
  if (parse == "raw") {
    return(content(response, as = "raw"))
  }

  text <- content(response, "text", encoding = "UTF-8")
  tryCatch(fromJSON(text), error = function(e) {
    # "List models" reads "list models" mid-sentence; "URL" keeps its case.
    name <- paste0(tolower(substr(context, 1, 1)), substring(context, 2))
    stop("Failed to decode JSON from ", name, " response: ",
      conditionMessage(e),
      call. = FALSE
    )
  })
}

#' @title Send One HTTP Request (Internal)
#' @description Wraps [httr::VERB()] so tests can replace the network call
#' with `testthat::local_mocked_bindings(send_request = ...)`.
#' @param method HTTP method.
#' @param url Request URL.
#' @param ... Passed to [httr::VERB()].
#' @return An httr response.
#' @importFrom httr VERB
#' @noRd
send_request <- function(method, url, ...) {
  VERB(method, url, ...)
}

#' @title Escape a Value for a URL Path or Query (Internal)
#' @description Used for model IDs here and for VERDICT run IDs, model IDs
#' and query values, so every client escapes the same way.
#' @param value Character scalar, such as a model ID.
#' @param path_segment Logical; TRUE (the default) when `value` becomes one
#'   segment of a URL path. Then "." and ".." are refused: escaping leaves
#'   dots alone, so they would still move the request to another endpoint
#'   ("/api/models/../predict" is "/api/predict"). Use FALSE for query values.
#' @param what What kind of ID `value` is, named in the error message.
#' @param hint Where to find a valid one, added to the error message.
#' @return The value with reserved URL characters percent-encoded.
#' @noRd
url_escape <- function(value, path_segment = TRUE, what = "model ID",
                       hint = "Use an ID from list_models().") {
  if (path_segment && value %in% c(".", "..")) {
    stop("\"", value, "\" is not a valid ", what, ". ", hint, call. = FALSE)
  }
  utils::URLencode(value, reserved = TRUE)
}

#' @title Raise an Error for a Failed HTTP Response (Internal)
#' @description Raises a `synthesize_api_error` that keeps the status code and
#' response body, so callers can inspect what the server returned. For 400 and
#' 422 responses the error also has class `synthesize_validation_error`, and a
#' structured `errors` list is shown as one readable line per problem.
#' @param response An httr response with a status of 400 or more.
#' @param context_msg Short name of the request, used in the message.
#' @param model_query_id Optional model query ID. It is kept on the condition
#'   as `model_query_id`, and named in the message even when a structured
#'   validation message replaces the default one.
#' @return Does not return; always raises an error.
#' @importFrom httr content status_code
#' @importFrom jsonlite fromJSON
#' @noRd
stop_api_error <- function(response, context_msg, model_query_id = NULL) {
  status <- status_code(response)
  body <- content(response, "text", encoding = "UTF-8")
  message <- paste0(
    context_msg, " request failed with status ", status, ": ", body
  )
  class <- c("synthesize_api_error", "simpleError", "error", "condition")
  if (!(status %in% c(400L, 422L))) {
    stop(structure(
      list(message = message, call = NULL, status_code = status,
           response_body = body, model_query_id = model_query_id),
      class = class
    ))
  }

  payload <- tryCatch(
    fromJSON(body, simplifyVector = FALSE),
    error = function(e) NULL
  )
  errors <- if (is.list(payload)) payload[["errors"]] else NULL
  scalar_text <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
  valid_issue <- function(x) {
    is.list(x) && scalar_text(x[["path"]]) && scalar_text(x[["message"]]) &&
      nzchar(trimws(x[["message"]]))
  }
  structured <- is.list(errors) && is.null(names(errors)) &&
    length(errors) > 0L && all(vapply(errors, valid_issue, logical(1)))
  if (structured) {
    summary <- payload[["error"]]
    if (!scalar_text(summary) || !nzchar(trimws(summary))) {
      summary <- "Invalid request"
    }
    lines <- vapply(errors, function(issue) {
      path <- if (nzchar(issue$path)) issue$path else "(request)"
      paste0("- ", path, ": ", issue$message)
    }, character(1))
    query_line <- if (!is.null(model_query_id)) {
      paste0("Model query ID: ", model_query_id)
    }
    message <- paste(
      c(paste0(summary, " (", status, "):"), lines, query_line),
      collapse = "\n"
    )
  }
  condition <- structure(
    list(message = message, call = NULL, status_code = status,
         response_body = body, response_json = payload,
         model_query_id = model_query_id),
    class = c("synthesize_validation_error", class)
  )
  stop(condition)
}
