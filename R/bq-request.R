bq_using_emulator <- function() {
  nzchar(Sys.getenv("BIGQUERY_EMULATOR_HOST"))
}

bq_host <- function() {
  host <- Sys.getenv("BIGQUERY_EMULATOR_HOST")
  if (!nzchar(host)) {
    return("https://bigquery.googleapis.com")
  }
  if (!grepl("^https?://", host)) {
    host <- paste0("http://", host)
  }
  sub("/+$", "", host)
}
base_url <- function() paste0(bq_host(), "/bigquery/v2/")
upload_url <- function() paste0(bq_host(), "/upload/bigquery/v2/")

prepare_bq_query <- function(query) {
  api_key <- Sys.getenv("BIGRQUERY_API_KEY")
  if (!nzchar(api_key)) {
    return(query)
  }
  query <- query %||% list()
  query[["key"]] <- query[["key"]] %||% api_key
  query
}

bq_path <- function(project, dataset = NULL, table = NULL, ...) {
  check_string(project, allow_null = TRUE)
  check_string(dataset, allow_null = TRUE)
  check_string(table, allow_null = TRUE)

  components <- c(
    projects = project,
    datasets = dataset,
    tables = table,
    ...
  )

  paste0(names(components), "/", components, collapse = "/")
}

bq_ua <- function() {
  paste0(
    "bigrquery/",
    utils::packageVersion("bigrquery"),
    " ",
    "(GPN:RStudio; )",
    " ",
    "gargle/",
    utils::packageVersion("gargle"),
    " ",
    "httr2/",
    utils::packageVersion("httr2")
  )
}

bq_body <- function(body, ...) {
  user <- toCamel(list(...))
  utils::modifyList(body, user)
}

bq_http_request <- function(url, token) {
  req <- httr2::request(url) |>
    httr2::req_user_agent(bq_ua())
  if (!is.null(token)) {
    req <- httr2::req_auth_bearer_token(req, token)
  }
  req
}

bq_request <- function(
  url,
  query = NULL,
  token = bq_token(),
  base = base_url()
) {
  bq_http_request(paste0(base, url), token) |>
    httr2::req_url_query(!!!prepare_bq_query(query))
}

bq_perform <- function(req, path = NULL, call = caller_env()) {
  tryCatch(
    httr2::req_perform(req, path = path),
    httr2_http = function(err) bq_abort(err$resp, call)
  )
}

bq_get <- function(url, query = NULL, raw = FALSE, token = bq_token()) {
  resp <- bq_request(url, query, token) |> bq_perform()
  if (raw) {
    httr2::resp_body_raw(resp)
  } else {
    httr2::resp_body_json(resp)
  }
}

bq_exists <- function(url, query = NULL, token = bq_token()) {
  bq_request(url, query, token) |> bq_req_exists()
}

bq_req_exists <- function(req) {
  resp <- req |>
    httr2::req_error(is_error = function(resp) {
      httr2::resp_is_error(resp) && httr2::resp_status(resp) != 404
    }) |>
    bq_perform()
  httr2::resp_status(resp) != 404
}

bq_get_paginated <- function(
  url,
  query = NULL,
  token = bq_token(),
  page_size = 50,
  max_pages = Inf,
  warn = TRUE
) {
  check_number_whole(max_pages, min = 1, allow_infinite = TRUE)
  check_number_whole(page_size, min = 1)

  if (!is.null(query$fields)) {
    query$fields <- paste0(query$fields, ",nextPageToken")
  }

  query <- utils::modifyList(list(maxResults = page_size), query %||% list())
  pages <- list()

  page <- bq_get(url, query = query, token = token)
  i <- 1
  pages[[i]] <- page
  page_token <- page$nextPageToken

  while (!is.null(page_token) && i < max_pages) {
    query$pageToken <- page_token
    page <- bq_get(url, query = query, token = token)

    i <- i + 1
    pages[[i]] <- page
    page_token <- page$nextPageToken
  }

  if (isTRUE(warn) && !is.null(page_token)) {
    warning(
      "Only first ",
      big_mark(max_pages * page_size),
      " results retrieved. ",
      "Adjust with `max_pages` and `page_size` parameters.",
      call. = FALSE
    )
  }

  pages
}

bq_delete <- function(url, query = NULL, token = bq_token()) {
  bq_request(url, query, token) |>
    httr2::req_method("DELETE") |>
    bq_perform()
  invisible(NULL)
}

bq_post <- function(url, body, query = NULL, token = bq_token()) {
  bq_request(url, query, token) |>
    httr2::req_body_json(body) |>
    bq_perform() |>
    httr2::resp_body_json() |>
    invisible()
}

bq_patch <- function(url, body, query = NULL, token = bq_token()) {
  bq_request(url, query, token) |>
    httr2::req_method("PATCH") |>
    httr2::req_body_json(body) |>
    bq_perform() |>
    httr2::resp_body_json()
}

# https://docs.cloud.google.com/bigquery/docs/reference/api-uploads
bq_upload <- function(
  url,
  metadata,
  media,
  query = list(),
  token = bq_token()
) {
  query <- utils::modifyList(
    list(fields = "jobReference", uploadType = "resumable"),
    query
  )

  resp <- bq_request(url, query, token, base = upload_url()) |>
    httr2::req_body_raw(metadata$content, type = metadata$type) |>
    bq_perform()

  # The session URL already includes all required query parameters.
  bq_http_request(httr2::resp_header(resp, "Location"), token) |>
    httr2::req_method("PUT") |>
    httr2::req_body_raw(media$content, type = media$type) |>
    bq_perform() |>
    httr2::resp_body_json()
}

bq_abort <- function(resp, call = caller_env()) {
  status <- httr2::resp_status(resp)
  class <- paste0("bigrquery_http_", status)
  error <- NULL
  if (identical(httr2::resp_content_type(resp), "application/json")) {
    error <- tryCatch(httr2::resp_body_json(resp)$error, error = \(e) NULL)
  }
  if (!is.list(error) || is.null(error$message)) {
    message <- paste0("HTTP error [", status, "]")
    if (httr2::resp_has_body(resp)) {
      message <- paste0(
        message,
        "\n",
        httr2::resp_body_string(resp, encoding = "UTF-8")
      )
    }
    cli::cli_abort(cli_escape(message), class = class, call = call)
  }

  reason <- if (length(error$errors) > 0) error$errors[[1L]]$reason
  message <- error$message
  if (!is.null(reason)) {
    advice <- NULL
    if (reason == "responseTooLarge") {
      # If message mentions "allowLargeResults", that's the right advice to
      # follow. But other times we get the error when a single page of results
      # is too large (e.g. for tables with many columns). By decreasing page
      # size, a single page of results is now small enough to return.
      if (!any(grepl("allowLargeResults", message, fixed = TRUE))) {
        advice <- "Try decreasing the `page_size` value of `bq_table_download()`"
      }
    } else if (reason == "rateLimitExceeded") {
      # bigrquery pulls results in parallel to increase throughput.
      # "rateLimitExceeded" can happen when those threads are making too many
      # requests within a brief time interval. Can slow threads down by asking
      # for bigger pages.
      advice <- "Try increasing the `page_size` value of `bq_table_download()`"
    }
    message <- c(
      cli_escape(paste0(message, " [", reason, "]")),
      i = advice
    )
    class <- c(paste0("bigrquery_", reason), class)
  } else {
    message <- cli_escape(message)
  }
  cli::cli_abort(message, class = class, call = call)
}
