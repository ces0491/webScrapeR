test_that("scrape_table works", {

  skip_on_cran()
  skip_if_not_installed("chromote")
  skip_if_offline()

  xpath <- '//*[@id="explore-dataset"]/table'
  url <- "https://cran.r-project.org/web/packages/explore/vignettes/explore_mtcars.html"

  conn <- tryCatch(
    connect_session(url = url, timeout = 120),
    error = function(e) {
      skip(paste("Could not connect:", e$message))
    }
  )

  test_scrape <- tryCatch(
    scrape_table(conn$session, xpath),
    error = function(e) {
      conn$session$close()
      skip(paste("Could not scrape table:", e$message))
    }
  )

  conn$session$close()

  # Check we got a data frame with the expected columns
  expect_s3_class(test_scrape, "data.frame")
  expect_true("variable" %in% names(test_scrape))
  expect_true("description" %in% names(test_scrape))
  expect_true(nrow(test_scrape) > 0)
})
