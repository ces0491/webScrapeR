test_that("download_link works", {

  skip_on_cran()
  skip_if_not_installed("chromote")
  skip_if_offline()

  # Skip this test as file-examples.com structure changes frequently
  skip("External website structure may have changed")

  conn <- tryCatch(
    connect_session(url = "https://file-examples.com/index.php/text-files-and-archives-download/"),
    error = function(e) {
      skip(paste("Could not connect:", e$message))
    }
  )

  xpath <- '//*[@id="table-files"]/tbody/tr[1]/td[5]/a[1]'

  tryCatch(
    download_link(conn$session, xpath),
    error = function(e) {
      conn$session$close()
      skip(paste("Could not download:", e$message))
    }
  )

  expected_data <- read.csv(file.path(tempdir(), "temp.csv"))

  conn$session$close()

  expect_true(inherits(expected_data, "data.frame"))
})
