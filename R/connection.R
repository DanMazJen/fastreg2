#' Start a session to connect to your register database
#'
#' @returns connection
#'
#' @export
#' @examples
#' my_connection <- start_session()
start_session <- function() {
  con <- DBI::dbConnect(duckdb::duckdb()) # Don't make all :memory: as we use temp
  # Setup config
  # memory_limit: Cap RAM usage (defaults to 80% of system RAM)
  # max_temp_directory_size: Cap disk spill size (defaults to 90% of free disk space)
  DBI::dbExecute(
    con,
    "
      SET temp_directory = '/data/duckdb_temp';
      SET memory_limit = '8GB'; 
      SET max_temp_directory_size = '60GB';
      SET threads = 4;
      SET preserve_insertion_order = false;
    "
  )
  return(con)
}
