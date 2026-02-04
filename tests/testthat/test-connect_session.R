test_that("connect_session works as expected", {

  skip_on_cran()
  skip_if_not_installed("chromote")
  skip_if_offline()

  url <- "https://www.r-project.org/"

  test_conn <- tryCatch(
    connect_session(url),
    error = function(e) {
      skip(paste("Could not connect:", e$message))
    }
  )

  test_url <- test_conn$session$Runtime$evaluate("window.location.href")$result$value

  test_conn$session$close()

  # R-project.org may redirect, so just check it's not about:blank
  expect_true(nchar(test_url) > 0)
  expect_false(test_url == "about:blank")
})

test_that("connect_session fails gracefully on invalid URL", {

  skip_on_cran()
  skip_if_not_installed("chromote")

  expect_error(
    connect_session("https://this-domain-definitely-does-not-exist-xyz123.com"),
    "Could not navigate"
  )
})
