#' Scrape tables from HTML nodes
#'
#' Extracts table data from a web page at the specified xpath location.
#'
#' @param session chromote session object (or connection list from connect_session)
#' @param xpath string indicating the xpath of the table you wish to scrape
#'
#' @return scraped table data as a \code{data.frame}
#' @export
#'
#' @examples
#' \dontrun{
#' conn <- connect_session("https://example.com/data")
#' table_data <- scrape_table(conn$session, xpath = "//table[@id='data']")
#' conn$session$close()
#' }
scrape_table <- function(session, xpath) {

  # Handle both direct session and connection list

  ses <- if (inherits(session, "ChromoteSession")) session else session$session

  # Get rendered page source (includes JavaScript-rendered content)
  page_source <- ses$Runtime$evaluate("document.documentElement.outerHTML")$result$value

  tbl_read <- xml2::read_html(page_source)
  tbl_node <- rvest::html_nodes(tbl_read, xpath = xpath)
  tbl_data <- rvest::html_table(tbl_node)[[1]]

  tbl_data
}
