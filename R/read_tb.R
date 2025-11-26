#'
#' function to import data from Thelma tbdb
#'
#' @name hatch
#' @importFrom dbplyr sql
#' @importFrom dplyr tbl select mutate left_join
#' @param tbdb_con connection to the thelma database made with `btn_open()`.
#' @export
#' @examples
#' thelma_file <- system.file("FinseChar.tbdb", package = "BTN")
#' con <- btn_open(thelma_file)
#' detections <- hatch(con)
#' btn_close(con)
hatch <- function(tbdb_con) {
  detections <- tbl(tbdb_con, "TagReadings") |>
    select(
      serial = "tbrSerialNo",
      ID = "tagID",
      epo = "secTimestampUTC",
      Data = "tagData",
      "tagCodeType",
      "usTimestamp",
      SNR = "tagSNR"
    ) |>
    mutate(frac = .data$usTimestamp / 1000000) |>
    select(-"usTimestamp") |>
    mutate(
      dti = .data$epo - .data$epo %% 600,
      dt_utc = sql("datetime(epo, 'unixepoch')")
    )

    sensors <- tbl(tbdb_con,  "TbrSensorReadings") |>
      select(
        serial = "tbrSerialNo",
        dt_sec_utc = "secTimestampUTC",
        "temperature",
        noise = "ambientNoise",
        peak = "ambientNoisePeak"
      ) |>
      mutate(temperature = (.data$temperature - 50) / 10) |>
      mutate(
        dti = .data$dt_sec_utc - .data$dt_sec_utc %% 600
      )

  dets <- left_join(detections, sensors,
    by = c("dti", "serial")
  ) |>
    select(-.data$dti)

  dets
}
