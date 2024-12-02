gs_object <- function(bucket, object) {
  structure(
    list(bucket = bucket, object = object),
    class = "gs_object"
  )
}

#' @export
as.character.gs_object <- function(x, ...) {
  format(x)
}

#' @export
format.gs_object <- function(x, ...) {
  sprintf("gs://%s/%s", x$bucket, x$object)
}

#' @export
print.gs_object <- function(x, ...) {
  cat_line("<gs_object> ", format(x))
  invisible(x)
}

gs_object_request <- function(x, token) {
  url <- sprintf(
    "https://storage.googleapis.com/storage/v1/b/%s/o/%s",
    x$bucket,
    x$object
  )
  bq_http_request(url, token)
}

gs_object_delete <- function(x, token = bq_token()) {
  gs_object_request(x, token) |>
    httr2::req_method("DELETE") |>
    bq_perform()
  invisible(NULL)
}

gs_object_exists <- function(x, token = bq_token()) {
  gs_object_request(x, token) |> bq_req_exists()
}
