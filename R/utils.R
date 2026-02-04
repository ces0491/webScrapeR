#' @importFrom dplyr %>% mutate row_number
#' @importFrom tidyr unnest spread
#' @importFrom tibble enframe
#' @importFrom stringr str_match str_remove_all
#' @importFrom jsonlite fromJSON
#' @importFrom anytime anytime
#' @importFrom rvest html_nodes html_table html_attr
#' @importFrom xml2 read_html
#' @importFrom glue glue
#' @importFrom chromote ChromoteSession
#' @importFrom checkmate assert_string assert_choice
NULL

# Declare global variables used in NSE to avoid R CMD check notes
utils::globalVariables(c("value", "name", "variable", "x"))
