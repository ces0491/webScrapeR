test_that("scrape_chart_ts returns expected structure", {

  skip_on_cran()
  skip_if_not_installed("chromote")

  # This test is skipped by default as it requires a page with Highcharts
  # using jQuery.getJSON pattern. Unskip and provide URL when such a page

  # is available for testing.
  skip("Requires a test URL with Highcharts jQuery.getJSON pattern")

  conn <- connect_session(url = "https://example.com/highcharts-page")

  chart_data <- scrape_chart_ts(conn$session)

  conn$session$close()

  expect_s3_class(chart_data, "data.frame")
  expect_true("date" %in% names(chart_data))
  expect_true("x" %in% names(chart_data))
  expect_true("y" %in% names(chart_data))
  expect_s3_class(chart_data$date, "Date")
})
