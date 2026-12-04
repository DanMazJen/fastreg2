#' Start a session to connect to your register database
#'
#' @returns A connection object that is used throughut the session interacting with the registers.
#'
#' @export
#' @examples
#' \dontrun{
#' my_connection <- start_session()
#' }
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


#' End a session and disconnectto the register database
#'
#' This triggers automatic clean-up of temporary files used only in your session.
#'
#' @param connection_object The output you get from `start_session()`.
#'
#' @returns The disconnected session object.
#'
#' @export
#' @examples
#' \dontrun{
#' end_session(my_connection)
#' }
end_session <- function(connection_object) {
  #Disconnect cleanly by triggering duckDB's temp file removal
  DBI::dbDisconnect(connection_object, shutdown = TRUE)
  # Manual clean-up if not...
  #unlink("data/duckdb_temp", recursive = TRUE)
  return(connection_object)
}
