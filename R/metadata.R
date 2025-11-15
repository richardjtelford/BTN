#'
#' functions to get receiver and tagging metadata into session
#'
#' @name smoltify
#' @importFrom dplyr mutate distinct case_when rename select right_join filter left_join bind_rows
#' @import tidyr
#' @param meta is an object brought in from the tagging metadata using the gsheet::gsheet2tbl function
#' @param receivers is an object brought in from the receivers sheet using the gsheet::gsheet2tbl function
#' @export

smoltify <- function(meta, receivers, detections) {

  meta <- clean_meta(meta)

  rec <- receivers |>
    as_tibble() |>
    filter(!is.na(.data$lon)) |>
    sf::st_as_sf(coords = c("lon", "lat")) |>
    sf::st_set_crs(4326) |>
    sf::st_transform(32633) |>
    (\(x) {bind_cols(sf::st_drop_geometry(x), sf::st_coordinates(x))})()
    rename(lon = .data$X, lat = .data$Y)

  receiver_locations <- seq.Date(as.Date("2020-01-01"), as.Date(Sys.Date()),
    by = "day"
  ) |>
    tidyr::expand_grid(rec) |>
    mutate(end = case_when(
      .data$end == "" | is.na(.data$end) ~ Sys.Date(),
      .default = lubridate::dmy(.data$end))) |>
    rename(value = 1) |>
    filter(.data$value >
      lubridate::dmy(.data$start) & .data$value < .data$end) |>
    select(
      .data$value, .data$Receiver, .data$Station,
      .data$Habitat, .data$depth, .data$sync, .data$lon,
      .data$lat
    ) |>
    rename(dti = .data$value, serial = .data$Receiver)

  redeploys <- m |>
    filter(.data$redeploy) |>
    distinct(.data$ID, .data$dmy)

  dets <- detections |>
    mutate(dti = lubridate::date(.data$dt)) |>
    left_join(receiver_locations, by = c("serial", "dti")) |>
    left_join(
      m |>
        filter(is.na(redeploy)) |>
        mutate(ID = as.integer(ID)) |>
        rename(Project = 5) |>
        select(ID,
          oid, tagCodeType, dmy, sensor, Spp, TL, Angler, fate,
          fatedate, Sex, Project, Transmitter,
          cs = "Capture site",
          rs = "Release Site", eq_temp, eq_depth, eq_accel
        ),
      by = c("ID", "tagCodeType")
    ) |>
    filter(lubridate::date(.data$dt) >= .data$dmy) |>
    filter(.data$dt < fatedate | is.na(.data$fatedate)) |>
    bind_rows(detections |>
      filter(ID %in% redeploys$ID) |>
      left_join(redeploys) |>
      filter(lubridate::date(.data$dt) >= dmy) |>
      select(-.data$dmy) |>
      mutate(dti = lubridate::date(.data$dt)) |>
      left_join(receiver_locations, by = c("serial", "dti")) |>
      left_join(
        m |>
          filter(.data$redeploy) |>
          mutate(ID = as.integer(ID)) |>
          rename(Project = 5) |> select(ID,
            oid, tagCodeType, dmy, sensor, Spp, TL, Angler, fate,
            fatedate, Sex, Project, Transmitter,
            cs = "Capture site",
            rs = "Release Site", eq_temp, eq_depth, eq_accel
          ),
        by = c("ID", "tagCodeType")
      ) |>
      filter(lubridate::date(.data$dt) >= .data$dmy) |>
      filter(.data$dt < fatedate | is.na(.data$fatedate)))

  dets <- dets |>
    mutate(Data = case_when(
      eq_depth == 1000 & sensor == "depth" ~ ((Data * 25) - 1000) * 0.01,
      eq_depth != 1000 & sensor == "depth" ~ (Data / 255) * eq_depth,
      sensor == "accel" ~ (Data / 255) * eq_accel,
      sensor == "temp" ~ (Data / 255) * eq_temp,
      .default = Data
    )) |>
    select(-eq_temp, -eq_accel, -eq_depth)

  dets
}
