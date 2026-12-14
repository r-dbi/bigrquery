test_that("storage requests use the bearer token directly", {
  gs <- gs_object("bucket", "object")
  httr2::local_mocked_responses(function(req) {
    expect_equal(
      httr2::req_get_url(req),
      "https://storage.googleapis.com/storage/v1/b/bucket/o/object"
    )
    expect_equal(
      httr2::req_get_headers(req, "reveal")$Authorization,
      "Bearer example"
    )
    httr2::response(if (httr2::req_get_method(req) == "GET") 404 else 204)
  })
  expect_identical(gs_object_exists(gs, token = "example"), FALSE)
  expect_invisible(gs_object_delete(gs, token = "example"))
})

test_that("can delete objects", {
  skip_if_no_auth()
  tb <- bq_table(bq_test_project(), "basedata", "mtcars")

  gs <- gs_test_object()
  expect_false(gs_object_exists(gs))

  bq_table_save(tb, gs)
  expect_true(gs_object_exists(gs))

  gs_object_delete(gs)
  expect_false(gs_object_exists(gs))
})

test_that("has useful print method", {
  expect_snapshot({
    gs_object("xxx", "yyy")
  })
})

test_that("coercing to character gives URI", {
  gs <- gs_object("xxx", "yyy")
  expect_equal(as.character(gs), "gs://xxx/yyy")
})
