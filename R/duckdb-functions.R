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


#' Title
#'
#' @param connection_object The output you get from `start_session()`.
#' @param old_parquet_file Path to the old parquet file.
#' @param new_parquet_file Path to the new parquet file.
#' @param primary_key The key on which you identify unique participants (kontakt/recnum or pnr).
#' @param only_differences Bool returning all cells or just the differences.
#' @param output Can be 'details', 'columns', or 'both'. Column filter column-wise diff.
#'
#' @returns Tibble of diff.
#'
#' @importFrom rlang .data
#' @export
#' @examples
#' \dontrun{
#' register_diff_details()
#' }
register_diff_details <- function(
  connection_object,
  old_parquet_file,
  new_parquet_file,
  primary_key,
  only_differences = TRUE,
  output = "details"
) {
  DBI::dbExecute(connection_object, "LOAD duck_diff;")

  # Build SQL queries
  old_query <- glue::glue_sql(
    "FROM read_parquet({old_parquet_file})",
    .con = connection_object
  )

  new_query <- glue::glue_sql(
    "FROM read_parquet({new_parquet_file})",
    .con = connection_object
  )

  # Quote queries as SQL string literals
  old_query_sql <- as.character(
    DBI::dbQuoteString(connection_object, as.character(old_query))
  )

  new_query_sql <- as.character(
    DBI::dbQuoteString(connection_object, as.character(new_query))
  )

  pk_sql <- as.character(
    DBI::dbQuoteString(connection_object, primary_key)
  )

  # Optional filter
  filter_sql <- if (only_differences) {
    " WHERE diff_status <> 'identical'"
  } else {
    ""
  }

  # Compare files
  sql <- paste0(
    "SELECT * FROM table_diff(",
    old_query_sql,
    ", ",
    new_query_sql,
    ", ",
    "pk := ",
    pk_sql,
    ",require_matching_columns := false)",
    filter_sql
  )

  # Retrieve results
  out <- DBI::dbGetQuery(connection_object, sql)

  # Column-level summary
  column_summary <- out |>
    dplyr::select(dplyr::ends_with("_diff_status")) |>
    tidyr::pivot_longer(
      cols = dplyr::everything(),
      names_to = "column",
      values_to = "status"
    ) |>
    dplyr::filter(.data$status == "different") |>
    dplyr::count(.data$column, name = "changed_rows") |>
    dplyr::mutate(
      column = sub("_diff_status$", "", .data$column)
    ) |>
    dplyr::arrange(dplyr::desc(.data$changed_rows))

  # Return selected output
  switch(
    output,
    details = out,
    columns = column_summary,
    both = list(
      details = out,
      columns = column_summary
    ),
    stop("output must be 'details', 'columns', or 'both'")
  )
}


#' Title
#'
#' @param connection_object The output you get from `start_session()`.
#' @param old_parquet_file Path to the old parquet file.
#' @param new_parquet_file Path to the new parquet file.
#' @param primary_key The key on which you identify unique participants (kontakt/recnum or pnr).
#'
#' @returns Tibble of diff.
#'
#' @export
#' @examples
#' \dontrun{
#' register_diff()
#' }
register_diff <- function(
  connection_object,
  old_parquet_file,
  new_parquet_file,
  primary_key
) {
  DBI::dbExecute(connection_object, "LOAD duck_diff;")

  # Build SQL queries
  old_query <- glue::glue_sql(
    "SELECT * FROM read_parquet({old_parquet_file})",
    .con = connection_object
  )

  new_query <- glue::glue_sql(
    "SELECT * FROM read_parquet({new_parquet_file})",
    .con = connection_object
  )

  # Quote the SQL queries as string literals
  old_query_sql <- as.character(
    DBI::dbQuoteString(connection_object, as.character(old_query))
  )

  new_query_sql <- as.character(
    DBI::dbQuoteString(connection_object, as.character(new_query))
  )

  pk_sql <- as.character(
    DBI::dbQuoteString(connection_object, primary_key)
  )

  # Compare files
  sql <- paste0(
    "SELECT * FROM table_diff_summary(",
    old_query_sql,
    ", ",
    new_query_sql,
    ", ",
    "pk := ",
    pk_sql,
    ",require_matching_columns := false)"
  )

  DBI::dbGetQuery(connection_object, sql)
}
