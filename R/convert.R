#' Title
#'
#' @param connection_object The output you get from `start_session()`.
#'
#' @returns The same `connection_object` you passed.
#'
#' @export
#' @examples
fastreg2_vaccinate <- function(connection_object) {
  DBI::dbExecute(connection_object, "INSTALL read_stat FROM community")
  return(connection_object)
}


#' Convert a single register SAS file to Parquet
#'
#' @param path
#' @param output_dir
#'
#' @returns
#'
#' @export
#' @examples
convert <- function(
  path,
  output_dir
) {
  # Initial checks.
  checkmate::assert_character(path)
  checkmate::assert_file_exists(path)
  checkmate::assert_string(output_dir)

  # load the read_stat extension
  DBI::dbExecute(session_login, "LOAD read_stat")

  # Convert SAS to Parquet
  DBI::dbExecute(
    session_login,
    glue::glue(
      "
      COPY (
      SELECT * 
      FROM read_stat('{path}')
      )
      TO '{output_dir}'
      (FORMAT PARQUET, COMPRESSION ZSTD)
      "
    )
  )
}
