test_that("api keys are added when present", {
  key <- "my.secret.key"
  withr::local_envvar(list(BIGRQUERY_API_KEY = key))

  expect_equal(prepare_bq_query(NULL), list(key = key))
  expect_equal(
    prepare_bq_query(list(herring_color = "red")),
    list(herring_color = "red", key = key)
  )
})

test_that("explicit api keys override env vars", {
  key <- "my.secret.key"
  withr::local_envvar(list(BIGRQUERY_API_KEY = key))

  expect_equal(
    prepare_bq_query(list(key = "my.other.key")),
    list(key = "my.other.key")
  )
})

test_that("BIGQUERY_EMULATOR_HOST overrides host", {
  withr::local_envvar(BIGQUERY_EMULATOR_HOST = NA)
  expect_equal(base_url(), "https://bigquery.googleapis.com/bigquery/v2/")

  withr::local_envvar(BIGQUERY_EMULATOR_HOST = "localhost:9050")
  expect_equal(base_url(), "http://localhost:9050/bigquery/v2/")
  expect_equal(upload_url(), "http://localhost:9050/upload/bigquery/v2/")

  withr::local_envvar(BIGQUERY_EMULATOR_HOST = "https://proxy.example.com/")
  expect_equal(base_url(), "https://proxy.example.com/bigquery/v2/")
})

test_that("no auth needed when using emulator", {
  withr::local_envvar(BIGQUERY_EMULATOR_HOST = "localhost:9050")
  expect_null(bq_token())
})

test_that("emulator requests use the configured host and API key without auth", {
  withr::local_envvar(
    BIGQUERY_EMULATOR_HOST = "localhost:9050",
    BIGRQUERY_API_KEY = "example"
  )
  httr2::local_mocked_responses(function(req) {
    expect_equal(
      httr2::req_get_url(req),
      "http://localhost:9050/bigquery/v2/projects/p?key=example"
    )
    expect_null(httr2::req_get_headers(req, "reveal")$Authorization)
    httr2::response(body = charToRaw("{}"))
  })
  expect_identical(bq_get("projects/p", raw = TRUE), charToRaw("{}"))
})

test_that("existence checks make one request and only suppress 404s", {
  httr2::local_mocked_responses(list(
    httr2::response(200),
    httr2::response(404),
    httr2::response(503)
  ))
  expect_identical(bq_exists("projects/p", token = NULL), TRUE)
  expect_identical(bq_exists("projects/p", token = NULL), FALSE)
  expect_error(
    bq_exists("projects/p", token = NULL),
    class = "bigrquery_http_503"
  )
})

test_that("BigQuery errors preserve the reason, status and literal braces", {
  httr2::local_mocked_responses(list(httr2::response(
    404,
    headers = list(`Content-Type` = "application/json; charset=UTF-8"),
    body = charToRaw(
      '{"error":{"message":"Missing {table}","errors":[{"reason":"notFound"}]}}'
    )
  )))
  err <- expect_error(
    bq_get("projects/p", token = NULL),
    class = "bigrquery_notFound"
  )
  expect_s3_class(err, "bigrquery_http_404")
  expect_match(
    conditionMessage(err),
    "Missing {table} [notFound]",
    fixed = TRUE
  )
})

test_that("errors without a reason still report the status and message", {
  httr2::local_mocked_responses(list(httr2::response(
    503,
    headers = list(`Content-Type` = "application/json"),
    body = charToRaw('{"error":{"message":"Unavailable","errors":[]}}')
  )))
  expect_error(
    bq_get("projects/p", token = NULL),
    "Unavailable",
    class = "bigrquery_http_503"
  )
})

test_that("non-JSON errors retain the status and server message", {
  httr2::local_mocked_responses(list(
    httr2::response(503, body = charToRaw("Unavailable {temporarily}"))
  ))
  err <- expect_error(
    bq_get("projects/p", token = NULL),
    class = "bigrquery_http_503"
  )
  expect_match(conditionMessage(err), "Unavailable {temporarily}", fixed = TRUE)
})

test_that("resumable uploads send serialized metadata and use the exact session URL", {
  withr::local_envvar(
    BIGQUERY_EMULATOR_HOST = "localhost:9050",
    BIGRQUERY_API_KEY = NA
  )
  session <- "http://localhost:9050/upload/session?id=a%2Fb"
  metadata <- list(
    type = "application/json",
    content = jsonlite::toJSON(list(x = 1))
  )
  media <- list(type = "application/vnd.apache.parquet", content = as.raw(0:3))
  httr2::local_mocked_responses(function(req) {
    if (httr2::req_get_method(req) == "POST") {
      expect_equal(
        httr2::req_get_url(req),
        "http://localhost:9050/upload/bigquery/v2/projects/p/jobs/?fields=jobReference&uploadType=resumable"
      )
      expect_equal(httr2::req_get_body_type(req), "string")
      expect_equal(
        as.character(httr2::req_get_body(req)),
        as.character(metadata$content)
      )
      return(httr2::response(headers = list(Location = session)))
    }
    expect_equal(httr2::req_get_method(req), "PUT")
    expect_equal(httr2::req_get_url(req), session)
    expect_identical(httr2::req_get_body(req), media$content)
    httr2::response(
      headers = list(`Content-Type` = "application/json"),
      body = charToRaw('{"jobReference":"job"}')
    )
  })
  expect_equal(
    bq_upload("projects/p/jobs/", metadata, media)$jobReference,
    "job"
  )
})

test_that("pagination warns if pages left on server", {
  skip_if_no_auth()

  expect_warning(
    bq_get_paginated(
      bq_path("bigquery-public-data", ""),
      query = list(fields = "datasets(datasetReference)"),
      page_size = 10,
      max_pages = 2
    ),
    "Only first 20 results"
  )
})

test_that("error call is forwarded all the way down", {
  skip_if_not(bq_authable())

  expect_snapshot(bq_job_meta("a.b.c"), error = TRUE)
})
