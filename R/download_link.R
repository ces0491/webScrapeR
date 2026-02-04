#' Download data from a link
#'
#' Extracts a download link from the page and downloads the file.
#'
#' @param session chromote session object (or connection list from connect_session)
#' @param xpath string indicating the xpath of the download data link button
#' @param save_dir string indicating the download directory - defaults to tempdir
#' @param save_as string indicating the save file name - defaults to temp with
#'   the extension provided by the download link
#'
#' @return NULL (invisibly). Downloads file as side effect.
#' @export
#'
#' @examples
#' \dontrun{
#' conn <- connect_session("https://example.com/downloads")
#' download_link(conn$session, xpath = "//a[@class='download']")
#' conn$session$close()
#' }
download_link <- function(session, xpath, save_dir = "temp", save_as = NULL) {

  # Handle both direct session and connection list
  ses <- if (inherits(session, "ChromoteSession")) session else session$session

  # Get rendered page source
  page_source <- ses$Runtime$evaluate("document.documentElement.outerHTML")$result$value

  raw_html <- xml2::read_html(page_source)
  link_node <- rvest::html_nodes(raw_html, xpath = xpath)
  link_str <- rvest::html_attr(link_node, "href")

  if (save_dir == "temp") {
    save_dir <- tempdir()
  } else {
    if (!dir.exists(save_dir)) {
      dir.create(save_dir, recursive = TRUE)
    }
  }

  ext <- strsplit(basename(link_str), split = "\\.")[[1]][2]
  if (is.null(save_as)) save_as <- paste0("temp.", ext)

  f <- file.path(save_dir, save_as)

  utils::download.file(url = link_str, destfile = f, quiet = TRUE)

  message("Data saved to ", f)

  invisible(NULL)
}
