#' Connect a session to a headless Chrome browser
#'
#' Creates a chromote session and navigates to the specified URL.
#' Includes settings to help bypass bot detection (e.g., Cloudflare).
#'
#' @param url string indicating the URL you wish to use
#' @param timeout numeric timeout in seconds for page load (default 60)
#' @param wait_for_cf numeric seconds to wait for Cloudflare challenge (default 5)
#'
#' @return a list with:
#'   \itemize{
#'     \item \code{session} - chromote session object
#'     \item \code{browser} - reference to the browser instance
#'   }
#' @export
#'
#' @examples
#' \dontrun{
#' conn <- connect_session("https://www.r-project.org")
#' # Use conn$session for scraping operations
#' conn$session$close()
#' }
connect_session <- function(url, timeout = 60, wait_for_cf = 5) {

  message("Starting a new session with headless Chrome browser...")

  ses <- chromote::ChromoteSession$new()

  # Set a realistic user agent to help avoid bot detection
  user_agent <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/120.0.0.0 Safari/537.36"
  ses$Network$setUserAgentOverride(userAgent = user_agent)

  # Enable JavaScript
  ses$Emulation$setScriptExecutionDisabled(value = FALSE)

  # Navigate and wait for the page to load
  ses$Page$navigate(url, wait_ = TRUE, timeout_ = timeout)

  # Try to wait for load event, but don't fail if it times out
  tryCatch(
    ses$Page$loadEventFired(wait_ = TRUE, timeout_ = timeout),
    error = function(e) {
      # Page may still be usable even if load event didn't fire
      message("Note: Page load event timed out, proceeding anyway...")
    }
  )

  # Wait for potential Cloudflare challenge to complete
  Sys.sleep(wait_for_cf)

  # Check if still on a challenge page and wait longer if needed
  title <- ses$Runtime$evaluate("document.title")$result$value
  if (!is.null(title) && grepl("moment|challenge|verify", title, ignore.case = TRUE)) {
    message("Waiting for security challenge to complete...")
    Sys.sleep(10)
  }

  current_url <- ses$Runtime$evaluate("window.location.href")$result$value

  if (is.null(current_url) || current_url == "about:blank" ||
      grepl("^chrome-error://", current_url)) {
    ses$close()
    stop(glue::glue("Could not navigate to the specified URL: {url}"))
  }

  message(glue::glue("Successfully connected to {url}"))

  connection <- list(
    session = ses,
    browser = ses$parent
  )

  connection
}
