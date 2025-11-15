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
    mutate(dti = epo - epo %% 600)

#    dt_utc := as.POSIXct(epo, origin = "1970-01-01", tz = "UTC")
  #   mutate(dt = lubridate::with_tz(.data$dt_utc, "Europe/Oslo")) |>
  #   select(
  #     .data$dt, .data$dt_utc, .data$epo, .data$frac,
  #     .data$serial, .data$tagCodeType, .data$ID, .data$Data
  #   ) |>
  #   mutate(dti = lubridate::round_date(.data$dt, "10 mins"))


  {
  sensors <- tbl(con, "TbrSensorReadings") |>
    select(
      serial = "tbrSerialNo",
      dt_sec_utc = "secTimestampUTC",
      "temperature",
      noise = "ambientNoise",
      peak = "ambientNoisePeak"
    ) |>
    mutate(temperature = (.data$temperature - 50) / 10) |>
    mutate(dti = dt_sec_utc - dt_sec_utc %% 600)

    # mutate(dt_utc = as.POSIXct(dt_sec_utc, origin = "1970-01-01", tz = "UTC"))

      #       mutate(dt = lubridate::with_tz(.data$dt_utc, "Europe/Oslo")) |>
      #       select(.data$dt, .data$serial, .data$temperature, .data$noise) |>
      #       mutate(dti = lubridate::round_date(.data$dt, "10 mins")) |>
      #       select(-.data$dt),
  }

  dets <- left_join(detections, sensors,
      by = c("dti", "serial")
    ) |>
    select(-.data$dti)

  dets
}
