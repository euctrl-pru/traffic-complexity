library(conflicted)
library(tidyverse)
library(eurocontrol)
library(withr)
library(airac)
library(arrow)
library(here)

conflicts_prefer(dplyr::filter)

withr::local_envvar(c(TZ = "UTC", ORA_SDTZ = "UTC", NLS_LANG = ".AL32UTF8"))
conn <- withr::local_db_connection(db_connection(schema = "PRU_READ"))

point_profiles_ftfm <- point_profiles_tidy(
  conn = conn,
  wef = "2025-07-14",
  til = "2025-07-15",
  profile = "FTFM"
) |>
  collect()

point_profiles_ctfm <- point_profiles_tidy(
  conn = conn,
  wef = "2025-07-14",
  til = "2025-07-15",
  profile = "CTFM"
) |>
  collect()

point_profiles_rtfm <- point_profiles_tidy(
  conn = conn,
  wef = "2025-07-14",
  til = "2025-07-15",
  profile = "RTFM"
) |>
  collect()

point_profiles_cpf <- point_profiles_tidy(
  conn = conn,
  wef = "2025-07-14",
  til = "2025-07-15",
  profile = "CPF"
) |>
  collect()

comparison <- full_join(
  point_profiles_ctfm,
  point_profiles_ftfm,
  by = c("FLIGHT_ID", "SEQ_ID"),
  suffix = c("_file1", "_file2"),
  relationship = "one-to-one"
) |>
  group_by(FLIGHT_ID)
summarise(
  rows_1 = sum(!is.na("TIME_OVER_file1")),
  rows_2 = sum(!is.na("TIME_OVER_file2")),
  .groups = "drop"
)

nrows_per_flight <- comparison |>
  group_by(FLIGHT_ID) |>
  summarise(
    rows_1 = sum(!is.na(TIME_OVER_file1)),
    rows_2 = sum(!is.na(TIME_OVER_file2)),
    .groups = "drop"
  )

different_points <- comparison |>
  filter(
    is.na(TIME_OVER_file1) |
      is.na(TIME_OVER_file2) |
      TIME_OVER_file1 != TIME_OVER_file2 |
      LONGITUDE_file1 != LONGITUDE_file2 |
      LATITUDE_file1 != LATITUDE_file2 |
      FLIGHT_LEVEL_file1 != FLIGHT_LEVEL_file2 |
      POINT_ID_file1 != POINT_ID_file2 |
      AIR_ROUTE_file1 != AIR_ROUTE_file2 |
      LOBT_file1 != LOBT_file2 |
      CALLSIGN_file1 != CALLSIGN_file2
  ) |>
  group_by(FLIGHT_ID)

different_time_points <- comparison |>
  filter(
    is.na(TIME_OVER_file1) |
      is.na(TIME_OVER_file2) |
      TIME_OVER_file1 != TIME_OVER_file2
  ) |>
  group_by(FLIGHT_ID)


airac("2026-07-14")

cucu <- purrr::partial(point_profiles_tidy, conn = conn, profile = "FTFM")
seq(as_date("2026-08-06"), as_date("2026-12-13"), by = "1 day") |>
  magrittr::extract(1:1) |>
  walk(
    ~ {
      cucu(
        wef = .x,
        til = as.Date(.x) + 1
      ) |>
        collect() |>
        arrow::write_parquet(here("data-raw", paste0("ftfm_", .x, ".parquet")))
    }
  )


point_profiles_ctfm <- point_profiles_ctfm |>
  rename(
    timestamp = TIME_OVER,
    longitude = LONGITUDE,
    latitude = LATITUDE,
    altitude = FLIGHT_LEVEL,
    callsign = CALLSIGN,
    flight_id = FLIGHT_ID
  ) |>
  group_by(flight_id)
#   filter(row_number() == 1) |>
#   ungroup() |>
#   plot_flight_horizontal()

europe <- c(left = 5, bottom = 35, right = 30, top = 52)

# let's just focus on 1 flight
trj_adsb_ctfm <- point_profiles_ctfm %>%
  dplyr::filter(
    flight_id == 287510366
  )


trrrj::plot_flight_horizontal(trj_adsb_ctfm, bbox = europe)

trrrj::plot_flight_vertical_distance(trrrj::cumulative_distance(trj_adsb_ctfm))

trrrj::cumulative_distance(trj_adsb_ctfm %>% filter(altitude > 0))


point_profiles_ftfm <- point_profiles_ftfm |>
  rename(
    timestamp = TIME_OVER,
    longitude = LONGITUDE,
    latitude = LATITUDE,
    altitude = FLIGHT_LEVEL,
    callsign = CALLSIGN,
    flight_id = FLIGHT_ID
  ) |>
  group_by(flight_id)
#   filter(row_number() == 1) |>
#   ungroup() |>
#   plot_flight_horizontal()

europe <- c(left = 5, bottom = 35, right = 30, top = 52)

# let's just focus on 1 flight
trj_adsb_ftfm <- point_profiles_ftfm %>%
  dplyr::filter(
    flight_id == 287510366
  )


trrrj::plot_flight_horizontal(trj_adsb_ftfm, bbox = europe)

trrrj::plot_flight_vertical_distance(trrrj::cumulative_distance(trj_adsb_ftfm))

trrrj::cumulative_distance(trj_adsb_ftfm %>% filter(altitude > 0))
