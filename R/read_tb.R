#'
#' function to import data from Thelma tbdb
#'
#' @name hatch
#' @import dplyr
#' @param tbdb_file is the name of the thelma database e.g. "PACE.tbdb"
#' @export
#' @examples
#' thelma_file <- system.file("FinseChar.tbdb", package = "BTN")
#' con <- btn_open(thelma_file)
#' detections <- hatch(con)
#' btn_close(con)
hatch <- function(tbdb_file) {
  detections <- tbl(con, "TagReadings") |>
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
      dti = epo - epo %% 600,
      dt_utc = sql("datetime(epo, 'unixepoch')")
    )

    sensors <- tbl(con, "TbrSensorReadings") |>
      select(
        serial = "tbrSerialNo",
        dt_sec_utc = "secTimestampUTC",
        "temperature",
        noise = "ambientNoise",
        peak = "ambientNoisePeak"
      ) |>
      mutate(temperature = (.data$temperature - 50) / 10) |>
      mutate(
        dti = dt_sec_utc - dt_sec_utc %% 600
      )

  dets <- left_join(detections, sensors,
    by = c("dti", "serial")
  ) |>
    select(-.data$dti)

  dets
}
