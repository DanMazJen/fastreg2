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
