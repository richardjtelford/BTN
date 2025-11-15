#'
#' functions to get receiver and tagging metadata into session
#'
#' @name smoltify
#' @import data.table
#' @import dplyr
#' @import tidyr
#' @param meta is an object brought in from the tagging metadata using the gsheet::gsheet2tbl function
#' @param receivers is an object brought in from the receivers sheet using the gsheet::gsheet2tbl function
#' @export

smoltify <- function(meta, receivers, detections) {
  m <- meta |>
    mutate(ID = as.numeric(.data$ID)) |>
    distinct(
      .data$Vendor,
      .data$tagCodeType,
      .data$ID,
      .data$n_ID,
      .data$redeploy,
      .data$eq_temp,
      .data$eq_depth,
      .data$eq_accel
    ) |>
    mutate(n_ID = n_ID - 1) |>
    mutate(ID2 = case_when(.data$n_ID == 0 ~
      NA_real_, .data$n_ID > 0 ~ ID + 1)) |>
    mutate(ID3 = case_when(.data$n_ID >=
      2 ~ .data$ID + 2, T ~ NA_real_)) |>
    mutate(ID4 = case_when(.data$n_ID ==
      3 ~ .data$ID + 3, T ~ NA_real_)) |>
    mutate(ID3 = case_when(.data$n_ID >=
      2 ~ .data$ID + 2, T ~ NA_real_)) |>
    mutate(oid = .data$ID) |>
    select(-.data$n_ID) |>
    tidyr::gather(
      key, value,
      -oid, -Vendor
    ) |>
    rename(ID = oid) |>
    right_join(meta |>
      mutate(ID = as.numeric(.data$ID))) |>
    mutate(key = case_when(
      grepl("-AT", .data$Transmitter) & value - ID == 0 ~ "temp",
      grepl("A-LP", .data$Transmitter) ~ "accel",
      grepl("-AT", .data$Transmitter) & value - ID == 1 ~ "accel",
      grepl("-DT", .data$Transmitter) & value - ID == 0 ~ "depth",
      grepl("-DT", .data$Transmitter) & value - ID == 1 ~ "temp",
      grepl("MT-", .data$Transmitter) & value - ID == 0 ~ "not eaten",
      grepl("MT-", .data$Transmitter) & value - ID == 1 ~ "eaten",
      grepl("MT-", .data$Transmitter) & value - ID == 2 ~ "temp",
      grepl("MT-", .data$Transmitter) & value - ID == 3 ~ "temp2",
      grepl("-T", .data$Transmitter) & value - ID == 0 ~ "temp",
      grepl("-P", .data$Transmitter) & value - ID == 0 ~ "not eaten",
      grepl("-P", .data$Transmitter) & value - ID == 1 ~ "eaten",
      grepl("-TAD", .data$Transmitter) & value - ID == 0 ~ "temp",
      grepl("-TAD", .data$Transmitter) & value - ID == 1 ~ "accel",
      grepl("-TAD", .data$Transmitter) & value - ID == 2 ~ "depth",
      grepl("-DAT", .data$Transmitter) & value - ID == 0 ~ "depth",
      grepl("-DAT", .data$Transmitter) & value - ID == 1 ~ "accel",
      grepl("-DAT", .data$Transmitter) & value - ID == 2 ~ "temp",
      grepl("-DTA", .data$Transmitter) & value - ID == 0 ~ "depth",
      grepl("-DTA", .data$Transmitter) & value - ID == 1 ~ "temp",
      grepl("-DTA", .data$Transmitter) & value - ID == 2 ~ "accel",
      grepl("-R", .data$Transmitter) & value - ID == 0 ~ "range",
      grepl("-D", .data$Transmitter) & value - ID == 0 ~ "depth",
      !grepl("-", .data$Transmitter) ~ "ID"
    )) |>
    filter(!is.na(.data$key) | .data$Vendor == "Vemco") |>
    rename(
      sensor = .data$key, oid = .data$ID,
      ID = .data$value
    ) |>
    mutate(dmy = lubridate::dmy(.data$dmy)) |>
    mutate(fatedate = lubridate::parse_date_time(
      .data$fatedate,
      c("dmy", "dmy_HM")
    )) |>
    rename(Project = "\nProject")


  rec <- receivers |>
    as_tibble() |>
    filter(!is.na(.data$lon)) |>
    sf::st_as_sf(., coords = c("lon", "lat")) |>
    sf::st_set_crs(4326) |>
    sf::st_transform(32633) |>
    methods::as(., "Spatial") |>
    as_tibble() |>
    rename(lon = .data$coords.x1, lat = .data$coords.x2)

  receiver_locations <- seq.Date(as.Date("2020-01-01"), as.Date(Sys.Date()),
    by = "day"
  ) |>
    tidyr::expand_grid(., rec) |>
    mutate(end = case_when(.data$end ==
      "" | is.na(.data$end) ~ Sys.Date(), T ~ lubridate::dmy(.data$end))) |>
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
    filter(.data$redeploy == T) |>
    distinct(.data$ID, .data$dmy)

  dets <- detections |>
    mutate(dti = lubridate::date(.data$dt)) |>
    left_join(receiver_locations, by = c("serial", "dti")) |>
    left_join(
      m |>
        filter(is.na(redeploy)) |>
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
          filter(.data$redeploy == T) |>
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
      sensor == "temp" ~ (Data / 255) * eq_temp, T ~ Data
    )) |>
    select(-eq_temp, -eq_accel, -eq_depth)

  return(dets)
}
