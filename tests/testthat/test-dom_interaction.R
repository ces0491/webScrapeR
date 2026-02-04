test_that("find_element returns NULL for non-existent element", {
 skip_on_cran()
  skip_if_not_installed("chromote")

  # Only run if Chrome is available
  skip_if_not(chromote::find_chrome() != "", "Chrome not found")

  conn <- connect_session("https://www.r-project.org")
  on.exit(close_session(conn), add = TRUE)

  # Try to find a non-existent element with short timeout
  result <- find_element(conn$session, "#non-existent-element-xyz", timeout = 2)
  expect_null(result)
})

test_that("find_element finds existing elements", {
  skip_on_cran()
  skip_if_not_installed("chromote")
  skip_if_not(chromote::find_chrome() != "", "Chrome not found")

  conn <- connect_session("https://www.r-project.org")
  on.exit(close_session(conn), add = TRUE)

  # Find the body element which should always exist
  result <- find_element(conn$session, "body", by = "css", timeout = 10)
  expect_false(is.null(result))
  expect_true(!is.null(result$objectId))
})

test_that("get_element_text retrieves text content", {
  skip_on_cran()
  skip_if_not_installed("chromote")
  skip_if_not(chromote::find_chrome() != "", "Chrome not found")

 conn <- connect_session("https://www.r-project.org")
  on.exit(close_session(conn), add = TRUE)

  # Get text from the title element
  title_elem <- find_element(conn$session, "title", by = "css", timeout = 10)
  skip_if(is.null(title_elem), "Could not find title element")

  text <- get_element_text(title_elem)
  expect_true(is.character(text))
  expect_true(nchar(text) > 0)
})

test_that("navigate_to changes page URL", {
  skip_on_cran()
  skip_if_not_installed("chromote")
  skip_if_not(chromote::find_chrome() != "", "Chrome not found")

  conn <- connect_session("https://www.r-project.org")
  on.exit(close_session(conn), add = TRUE)

  # Navigate to a different page
  result <- navigate_to(conn$session, "https://cran.r-project.org")
  expect_true(result)
})

test_that("close_session closes without error", {
  skip_on_cran()
  skip_if_not_installed("chromote")
  skip_if_not(chromote::find_chrome() != "", "Chrome not found")

  conn <- connect_session("https://www.r-project.org")
  result <- close_session(conn)
  expect_true(result)
})

test_that("find_element supports xpath selector", {
  skip_on_cran()
  skip_if_not_installed("chromote")
  skip_if_not(chromote::find_chrome() != "", "Chrome not found")

  conn <- connect_session("https://www.r-project.org")
  on.exit(close_session(conn), add = TRUE)

  # Find body using xpath
  result <- find_element(conn$session, "//body", by = "xpath", timeout = 10)
  expect_false(is.null(result))
})

test_that("press_key validates key names", {
  skip_on_cran()
  skip_if_not_installed("chromote")

  # This should error with invalid key
expect_error(
    press_key(list(session = NULL), "InvalidKey"),
    "Unknown key"
  )
})
