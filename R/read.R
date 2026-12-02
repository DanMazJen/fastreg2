#' Title
#'
#' @param session_login
#' @param register_name
#' @param work_dir
#'
#' @returns A `tbl_duckdb_connection` that is a lazy SQL evaluation until `collect()`` is called
#'
#' @export
#' @examples
#' bef <- read_register(session_login, "bef", "data/E/workdata/701020/parquet")
#'
read_register <- function(session_login, register_name, work_dir) {
  register_tbl <- dplyr::tbl(
    session_login,
    dplyr::sql(glue::glue(
      "
            SELECT *
            FROM read_parquet(
                '{work_dir}/{register_name}/**/*.parquet',
                hive_partitioning = true,
                union_by_name = true
                )
            "
    ))
  )

  return(register_tbl)
}
