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
#' Converts a SAS file to a Hive-partitioned Parquet dataset.
#' Files belonging to the same register are stored in the same
#' partition directory. Existing data is preserved.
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
#' purrr::map(\(path) convert_one_file(path, output_dir = workdata_dir))
#' }
convert_one_file <- function(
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


#' Convert a single register SAS file to Parquet
#'
#' Converts a SAS file to a Hive-partitioned Parquet dataset.
#' Files belonging to the same register are stored in the same
#' partition directory. Existing data is preserved.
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
#' purrr::map(\(path) convert_register(path, output_dir = workdata_dir))
#' }
convert_register <- function(
  connection_object,
  sas_file_path,
  output_dir
) {
  # Initial checks.
  checkmate::assert_character(sas_file_path)
  checkmate::assert_file_exists(sas_file_path)
  checkmate::assert_string(output_dir)

  # Prepare variables used in repeat below.
  partition_path <- create_partition_path(sas_file_path, output_dir)

  # No schema?

  # add sort for specific register
  # e.g., pnr, dates etc...

  # No warning about 32 bit issue?

  # Ensure output directory exists.
  fs::dir_create(output_dir)

  # load the read_stat extension
  DBI::dbExecute(connection_object, "LOAD read_stat")

  # Convert SAS to Parquet
  # PER_THREAD_OUTPUT allows unique names for parallel processing
  # Notice double {{}} around uuid as this is for duckdb and not glue!
  # FILENAME_PATTERN 'part-{{uuid}}' is only applicable for duckdb PARTITIONING by a variable.
  DBI::dbExecute(
    connection_object,
    glue::glue_sql(
      "
      COPY (
        SELECT *
        FROM read_stat({sas_file_path})
      )
      TO {partition_path}
      (
        FORMAT PARQUET,
        COMPRESSION ZSTD,
        COMPRESSION_LEVEL 3,
        PER_THREAD_OUTPUT true,
        ROW_GROUP_SIZE 245_760
      )
      ",
      .con = connection_object
    )
  )
  return(connection_object)
}


#' Create partition path
#'
#' Gets the year and register name from the file name in `path` and creates
#' a partition path `{output_dir}/{register_name}/year={year}/`.
#'
#' @inheritParams convert
#'
#' @returns The partition path.
#'
#' @keywords internal
#' @noRd
create_partition_path <- function(path, output_dir) {
  year <- get_year_from_filename(path)
  # Following the default `null_fallback` in arrow::hive_partition()
  # https://arrow.apache.org/docs/r/reference/hive_partition.html#arg-null-fallback.
  year_partition <- dplyr::if_else(
    is.na(year),
    "__HIVE_DEFAULT_PARTITION__",
    as.character(year)
  )
  partition_path <- fs::path(
    output_dir,
    get_register_name(path),
    glue::glue("year={year_partition}")
  )
  fs::dir_create(partition_path, recurse = TRUE)
  partition_path
}

#' Get year from file name
#'
#' The year is determined as the first four consecutive numbers starting with
#' 19 or 20 in the file name (i.e., years 1900-2099).
#'
#' @param path A file path.
#'
#' @returns The year, or `NA` if no year is found.
#'
#' @keywords internal
#' @noRd
get_year_from_filename <- function(path) {
  path |>
    fs::path_file() |>
    stringr::str_extract("(19|20)\\d{2}") |>
    as.integer()
}

#' Get the register names from file paths
#'
#' Removes all non-letters from the file names in `path`.
#'
#' @param path One or more file paths.
#'
#' @returns A character vector of register names.
#'
#' @keywords internal
#' @noRd
get_register_name <- function(path) {
  path |>
    fs::path_file() |>
    fs::path_ext_remove() |>
    # Remove everything that's not a letter except underscores.
    stringr::str_remove_all("[^[:alpha:]_]") |>
    stringr::str_to_lower()
}

####### Check row count...
# result <- DBI::dbGetQuery(
#   connection_object,
#   glue::glue_sql(
#     "
#     SELECT COUNT(*) AS nrows
#     FROM read_stat({sas_file_path})
#     ",
#     .con = connection_object
#   )
# )

# nrows <- result$nrows[[1]]

# if (nrows > .Machine$integer.max) {
#   stop("The SAS file contains more rows than the 32-bit integer limit.")
# }

# ####
# nrows <- DBI::dbGetQuery(
#   connection_object,
#   glue::glue_sql(
#     "
#     SELECT COUNT(*) AS nrows
#     FROM read_stat({sas_file_path})
#     ",
#     .con = connection_object
#   )
# )$nrows[[1]]

# if (nrows > .Machine$integer.max) {
#   cli::cli_warn(
#     "File contains {format(nrows, big.mark = ',')} rows, exceeding the 32-bit integer limit."
#   )
# }
