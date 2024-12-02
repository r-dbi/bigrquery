test_that("bq_token() renews the expiry after each refresh", {
  withr::local_envvar(BIGQUERY_EMULATOR_HOST = NA)
  cred <- new.env()
  class(cred) <- "Token2.0"
  cred$credentials <- list(
    access_token = "old",
    expires_at = 0,
    expires_in = 60
  )
  cred$can_refresh <- function() TRUE
  refreshes <- 0L
  cred$refresh <- function() {
    refreshes <<- refreshes + 1L
    cred$credentials <- list(
      access_token = paste0("new", refreshes),
      expires_in = 60
    )
  }
  local_mocked_bindings(
    .auth = gargle::init_AuthState(package = "bigrquery"),
    token_fetch = function(...) cred
  )

  bq_auth()
  expect_identical(bq_token(), "new1")
  expect_identical(bq_token(), "new1")
  cred$credentials$expires_at <- NULL
  expect_identical(bq_token(), "new2")
  expect_identical(bq_token(), "new2")
})

test_that("bq_user() works", {
  skip_if_no_auth()
  expect_match(bq_user(), "@.*[.]iam[.]gserviceaccount[.]com")
})

test_that("useful error if can't auth", {
  local_mocked_bindings(token_fetch = function(...) NULL)

  expect_snapshot(bq_auth(), error = TRUE)
})

test_that("bq_auth_configure checks its inputs", {
  expect_snapshot(error = TRUE, {
    bq_auth_configure(1, 1)
    bq_auth_configure(client = 1)
    bq_auth_configure(path = 1)
  })
})
