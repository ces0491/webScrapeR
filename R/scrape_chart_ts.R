#' Scrape timeseries data from Highcharts
#'
#' Extracts timeseries data from Highcharts JavaScript charts by parsing
#' the page source for jQuery.getJSON calls.
#'
#' @param session chromote session object (or connection list from connect_session)
#'
#' @return \code{data.frame} containing date and value columns
#' @export
#'
#' @examples
#' \dontrun{
#' conn <- connect_session("https://example.com/chart")
#' chart_data <- scrape_chart_ts(conn$session)
#' conn$session$close()
#' }
scrape_chart_ts <- function(session) {

  # Handle both direct session and connection list
  ses <- if (inherits(session, "ChromoteSession")) session else session$session

  # Get page source using chromote's Runtime.evaluate
  pg_source <- ses$Runtime$evaluate("document.documentElement.outerHTML")$result$value

  source_data_link <- stringr::str_match(pg_source, "jQuery.getJSON\\('(.*?)',")[,2]
  source_data_link_clean <- stringr::str_remove_all(source_data_link, "amp;")

  source_data <- jsonlite::fromJSON(source_data_link_clean)
  data_quote <- tibble::enframe(source_data$quote)

  chart_data_df <- data_quote %>%
    tidyr::unnest(value) %>%
    dplyr::mutate(name = as.numeric(name)) %>%
    dplyr::mutate(variable = ifelse((dplyr::row_number() %% 2) == 1, "x", "y")) %>%
    tidyr::spread(variable, value) %>%
    dplyr::mutate(date = as.Date(anytime::anytime(x/1000)))

  chart_data_df
}
