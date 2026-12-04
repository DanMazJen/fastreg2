#' Vaccinate your fastreg2 converter
#'
#' Installs the `read_stat` community extension.
#'
#' @param connection_object The output you get from `start_session()`.
#'
#' @returns The same `connection_object` you passed.
#'
#' @export
#' @examples
#' \dontrun{
#' fastreg2_vaccinate(my_connection)
#' }
fastreg2_vaccinate <- function(connection_object) {
  DBI::dbExecute(connection_object, "INSTALL read_stat FROM community")
  return(connection_object)
}


#' Convert a single register SAS file to Parquet
#'
#' @param connection_object The output you get from `start_session()`.
#' @param sas_file_path The path to the `.sas7bdat` file
#' @param output_dir The path
#'
#' @returns The same `connection_object` you passed.
#'
#' @export
#' @examples
#' \dontrun{
#' rawdata_dir |>
#' fastreg::list_sas_files() |>
#' purrr::map(\(path) convert(path, output_dir = workdata_dir))
#' }
convert <- function(
  connection_object,
  sas_file_path,
  output_dir
) {
  # Initial checks.
  checkmate::assert_character(sas_file_path)
  checkmate::assert_file_exists(sas_file_path)
  checkmate::assert_string(output_dir)

  # Ensure output directory exists.
  fs::dir_create(output_dir)

  # File name of the sas file
  file_name <- fs::path_file(sas_file_path) |>
    fs::path_ext_remove()

  # File path for the converted file
  full_out_path <- fs::path(output_dir, file_name, ext = "parquet")

  # load the read_stat extension
  DBI::dbExecute(connection_object, "LOAD read_stat")

  # Convert SAS to Parquet
  DBI::dbExecute(
    connection_object,
    glue::glue_sql(
      "
      COPY (
      SELECT * 
      FROM read_stat({sas_file_path})
      )
      TO {full_out_path}
      (FORMAT PARQUET,
      COMPRESSION ZSTD)
      ",
      .con = connection_object
    )
  )
  return(connection_object)
}
