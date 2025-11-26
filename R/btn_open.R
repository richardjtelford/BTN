#' Open themla database
#'
#' @param path Path of the name of the thelma database
#' @details   To see all available tables: `DBI::dbListObjects(con)`

#' @returns Database connection
#' @export

btn_open <- function(path) {
  con <- DBI::dbConnect(RSQLite::SQLite(), dbname = path)
  con
}

#' Close themla database
#' @param con Connection to thelma database made with `btn_open`.
#' @export

btn_close <- function(con) {
  DBI::dbDisconnect(con)
}
