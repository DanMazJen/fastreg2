#' Upload a temporary table to your `fastreg` session
#'
#' @param connection_object The output you get from `start_session()`.
#' @param table_name The table name you want to use (as string).
#' @param table_object The `data.frame` or `tibble` object with the data.`
#'
#' @returns The same `connection_object` you passed.
#'
#' @export
#' @examples
#' \dontrun{
#' upload_table_temporarily(my_session, "iris_table", iris)
#' }
upload_table_temporarily <- function(
  connection_object,
  table_name,
  table_object
) {
  checkmate::assert_string(table_name)
  checkmate::assert_data_frame(table_object)

  DBI::dbWriteTable(
    conn = connection_object,
    name = table_name,
    value = table_object,
    temporary = TRUE,
    overwrite = TRUE
  )

  return(connection_object)
}
