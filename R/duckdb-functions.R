#' Summarise register
#'
#' Get an overview of a register dataset, including column names,
#' data types, null values, unique values, and descriptive statistics.
#'
#' @param register_tbl A database-backed lazy table, typically the
#'   output of `read_register()`.
#'
#' @returns A data frame containing summary statistics for each column.
#'
#' @export
#' @examples
#' \dontrun{
#' bef <- read_register(connection_object, "bef", "data/E/workdata/701020/parquet")
#' bef_summary <- summarise_register(bef)
#' }
summarise_register <- function(register_tbl) {
  con <- dbplyr::remote_con(register_tbl)

  query <- dbplyr::sql_render(register_tbl)

  summary <- DBI::dbGetQuery(
    con,
    paste("SUMMARIZE", as.character(query))
  )

  return(summary)
}
