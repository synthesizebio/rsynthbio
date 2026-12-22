#' Build an httr response object for tests
#'
#' @param status HTTP status code
#' @param body Response body, as a string or raw vector
#' @param type Content-Type header value
#' @return An object of class `response` that httr::content() can read
fake_response <- function(status, body, type = "application/json") {
  if (is.character(body)) body <- charToRaw(body)
  structure(
    list(
      url = "https://example.com", status_code = status,
      headers = list(`Content-Type` = type), content = body
    ),
    class = "response"
  )
}
