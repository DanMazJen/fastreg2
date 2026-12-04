#' Title
#'
#' @param connection_object The output you get from `start_session()`.
#' @param register_name The name of the register type you want to work with.
#' @param work_dir The directory that register's parquet files are stored in.
#'
#' @returns A `tbl_duckdb_connection` that is a lazy SQL evaluation until `collect()`` is called
#'
#' @export
#' @examples
#' \dontrun{
#' bef <- read_register(connection_object, "bef", "data/E/workdata/701020/parquet")
#' }
read_register <- function(connection_object, register_name, work_dir) {
  register_tbl <- dplyr::tbl(
    connection_object,
    dplyr::sql(
      glue::glue(
        "
            SELECT *
            FROM read_parquet(
                '{work_dir}/{register_name}/**/*.parquet',
                hive_partitioning = true,
                union_by_name = true
                )
            "
      )
    )
  )

  return(register_tbl)
}
