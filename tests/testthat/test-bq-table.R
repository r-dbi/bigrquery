test_that("can create and delete tables", {
  bq_mtcars <- bq_test_table()
  expect_false(bq_table_exists(bq_mtcars))

  bq_table_create(
    bq_mtcars,
    mtcars,
    friendly_name = "Motor Trend Car Road Tests",
    description = "The data was extracted from the 1974 Motor Trend US magazine",
    labels = list(category = "test")
  )
  expect_true(bq_table_exists(bq_mtcars))

  expect_equal(bq_table_delete(bq_mtcars), bq_mtcars)
  expect_false(bq_table_exists(bq_mtcars))
})

test_that("can retrieve table size information", {
  bq_mtcars <- bq_table(bq_test_project(), "basedata", "mtcars")
  expect_equal(bq_table_nrow(bq_mtcars), 32)
  expect_equal(as.numeric(bq_table_size(bq_mtcars)), 2816)
})

test_that("can create table with schema", {
  tb <- bq_test_table()

  df <- data.frame(x = 1, y = "a")
  bq_table_create(tb, "df", fields = df)

  fields <- bq_table_fields(tb)
  expect_equal(fields, as_bq_fields(df))
})

test_that("can round trip to non-default location", {
  dallas <- bq_test_dataset(location = "us-south1")
  df1 <- tibble(x = 1:10, y = letters[1:10])

  bq_df <- bq_table(dallas, "df")
  bq_table_upload(bq_df, df1, api = "arrow")

  df2 <- bq_table_download(bq_df, api = "json")
  df2 <- df2[order(df2$x), names(df1)] # BQ doesn't guarantee order
  rownames(df2) <- NULL

  expect_equal(df1, df2)
})

test_that("can roundtrip via save + load", {
  tb1 <- bq_table(bq_test_project(), "basedata", "mtcars")
  tb2 <- bq_test_table()
  gs <- gs_test_object()

  bq_table_save(tb1, gs)
  defer(gs_object_delete(gs))
  bq_table_load(tb2, gs)

  df <- bq_table_download(tb2, api = "json")
  expect_equal(dim(df), c(32, 11))
})

test_that("can copy table from public dataset", {
  my_natality <- bq_test_table()

  out <- bq_table_copy("publicdata.samples.natality", my_natality)
  expect_equal(out, my_natality)
  expect_true(bq_table_exists(my_natality))
})

# data-types --------------------------------------------------------------

test_that("can round trip atomic vectors", {
  df1 <- tibble(
    lgl = c(FALSE, TRUE, NA),
    int = c(-1, 1, NA),
    dbl = c(-1.5, 1.5, NA),
    chr = c("A", "B", NA)
  )

  bq_df <- bq_test_table()
  bq_table_upload(bq_df, df1, api = "arrow")

  df2 <- bq_table_download(bq_df, bigint = "integer", api = "json")
  df2 <- df2[order(df2[[1]]), names(df1)] # BQ doesn't gaurantee order
  rownames(df2) <- NULL

  expect_equal(df1, df2)
})

test_that("can round-trip POSIXt to either TIMESTAMP or DATETIME", {
  x <- as.POSIXct("2020-01-01 09:00", tz = "UTC")
  df <- tibble(timestamp = x, datetime = x)

  tb <- bq_table_create(
    bq_test_table(),
    bq_fields(list(
      bq_field("timestamp", "TIMESTAMP"),
      bq_field("datetime", "DATETIME")
    ))
  )
  bq_table_upload(tb, df, api = "arrow")
  df2 <- bq_table_download(tb, api = "json")
  expect_equal(df2[names(df)], df)
})

test_that("can round trip data frame with list-cols", {
  tb <- bq_test_table()

  df1 <- tibble::tibble(
    val = 1.5,
    array = list(1L:5L),
    struct = list(list(x = "a", y = 1.5, z = 2L)),
    array_struct = list(tibble::tibble(x = "a", y = 1.5, z = 2L))
  )
  bq_table_upload(tb, df1, api = "arrow")

  df2 <- bq_table_download(tb, bigint = "integer", api = "json")
  # restore column order
  df2 <- df2[names(df1)]
  df2$struct[[1]] <- df2$struct[[1]][c("x", "y", "z")]
  df2$array_struct[[1]] <- df2$array_struct[[1]][c("x", "y", "z")]

  # Converting to dataframe to avoid getting the error:
  # Can't join on 'array' x 'array' because of incompatible types (list / list)
  df1 <- as.data.frame(df1)
  df2 <- as.data.frame(df2)
  expect_equal(df1, df2)
})

test_that("can create table field description", {
  partition_table <- bq_test_table()

  bq_table_create(
    partition_table,
    fields = bq_fields(list(bq_field(
      "id",
      "integer",
      description = "Key field"
    )))
  )

  meta <- bq_table_meta(partition_table)
  expect_equal(meta$schema$fields[[1]]$description, "Key field")
})

test_that("can patch table with new fields in the schema", {
  tb <- bq_test_table()
  df <- data.frame(id = 1)
  bq_table_create(tb, fields = df)

  df.patch <- data.frame(id = 1, title = "record name")
  bq_table_patch(tb, fields = df.patch)

  tb.meta <- bq_table_meta(tb)
  expect_equal(
    tb.meta$schema$fields[[2]]$name,
    "title"
  )
})

test_that("can round-trip GEOGRAPHY", {
  skip_if_not_installed("wk")

  df <- tibble(geography = wk::wkt("POINT(30 10)"))

  tb1 <- bq_table_create(bq_test_table(), as_bq_fields(df))
  bq_table_upload(tb1, df, api = "arrow")
  df1 <- bq_table_download(tb1, api = "json")
  expect_equal(df1, df)
})

test_that("can round-trip BYTES", {
  df <- tibble(x = blob::blob(charToRaw("hi!"), charToRaw("bye")))

  tb1 <- bq_table_create(bq_test_table(), as_bq_fields(df))
  bq_table_upload(tb1, df, api = "arrow")
  df1 <- bq_table_download(tb1, api = "json")
  expect_equal(df1, df)
})

# api = "arrow" upload ----------------------------------------------------

test_that("arrow upload can round-trip atomic vectors, POSIXt, GEOGRAPHY, BYTES, and list-cols", {
  skip_if_not_installed("bigrquerystorage")
  skip_if_not_installed("wk")

  df1 <- tibble(
    lgl = c(FALSE, TRUE, NA),
    int = c(-1L, 1L, NA),
    dbl = c(-1.5, 1.5, NA),
    chr = c("A", "B", NA),
    ts = as.POSIXct(
      c("2020-01-01 09:00:00", "2020-01-02 10:00:00", NA),
      tz = "UTC"
    ),
    geo = wk::wkt(c("POINT(30 10)", "POINT(15 5)", NA)),
    raw_bytes = blob::blob(charToRaw("hi!"), charToRaw("bye"), NULL),
    array = list(1L:3L, integer(), 4L:5L),
    struct = tibble(
      x = c("a", "b", NA),
      y = c(1.5, 2.5, NA),
      z = c(2L, 3L, NA)
    ),
    array_struct = list(
      tibble(x = c("a", "b"), y = c(1.5, 2.5), z = c(2L, 3L)),
      tibble(x = character(), y = double(), z = integer()),
      tibble(x = "c", y = 3.5, z = 4L)
    )
  )

  bq_df <- bq_test_table()
  bq_table_upload(bq_df, df1, api = "arrow")

  df2 <- bq_table_download(bq_df, bigint = "integer", api = "arrow")
  expect_equal(df2, df1)

  df3 <- bq_table_download(bq_df, bigint = "integer", api = "json")
  expect_equal(df3$lgl, df1$lgl)
  expect_equal(df3$int, df1$int)
  expect_equal(df3$dbl, df1$dbl)
  expect_equal(df3$chr, df1$chr)
})

test_that("arrow upload warns when json_digits is supplied", {
  skip_if_not_installed("bigrquerystorage")

  tb <- bq_test_table()
  expect_warning(
    bq_table_upload(tb, data.frame(x = 1.5), api = "arrow", json_digits = 4),
    "json_digits"
  )
})
