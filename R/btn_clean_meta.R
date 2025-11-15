#' Clean metadata
#'
#' @param meta Metadata
#'
#' @importFrom dplyr mutate distinct select rename right_join case_when
#' @importFrom tidyr pivot_longer
btn_clean_meta <- function(meta) {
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
    mutate(
      n_ID = .data$n_ID - 1,
      ID2 = case_when(.data$n_ID == 0 ~ NA_real_,
                      .data$n_ID > 0 ~ ID + 1),
      ID3 = case_when(.data$n_ID >= 2 ~ .data$ID + 2, .default = NA),
      ID4 = case_when(.data$n_ID == 3 ~ .data$ID + 3, .default = NA),
      ID3 = case_when(.data$n_ID >= 2 ~ .data$ID + 2, .default = NA),
      oid = .data$ID
    ) |>
    select(-.data$n_ID) |>
    pivot_longer(
      -c("oid", "Vendor"),
      names_to = "key", values_to = "value",
    ) |>
    rename(ID = .data$oid) |>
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
    mutate(
      dmy = lubridate::dmy(.data$dmy),
      fatedate = lubridate::parse_date_time(.data$fatedate, c("dmy", "dmy_HM")
    )) |>
    rename(Project = "\nProject")

  m
}
