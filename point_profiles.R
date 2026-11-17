library(conflicted)
library(tidyverse)
library(eurocontrol)
library(withr)
library(airac)
library(arrow)
library(here)
library(plotly)

conflicts_prefer(dplyr::filter)
conflicts_prefer(plotly::layout)

withr::local_envvar(c(TZ = "UTC", ORA_SDTZ = "UTC", NLS_LANG = ".AL32UTF8"))
conn <- withr::local_db_connection(db_connection(schema = "PRU_READ"))

# Load different trajectory profiles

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

point_profiles_cpf <- point_profiles_tidy(
  conn = conn,
  wef = "2025-07-14",
  til = "2025-07-15",
  profile = "CPF"
) |>
  collect()

# Compare the two profiles

comparison <- full_join(
  point_profiles_ctfm,
  point_profiles_ftfm,
  by = c("FLIGHT_ID", "SEQ_ID"),
  suffix = c("_file1", "_file2"),
  relationship = "one-to-one"
) |>
  group_by(FLIGHT_ID)
summarise(
  ctfm_points = sum(!is.na("TIME_OVER_file1")),
  ftfm_points = sum(!is.na("TIME_OVER_file2")),
  .groups = "drop"
)

nrows_per_flight <- comparison |>
  group_by(FLIGHT_ID) |>
  summarise(
    ctfm_points = sum(!is.na(TIME_OVER_file1)),
    ftfm_points = sum(!is.na(TIME_OVER_file2)),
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
trj_adsb_ctfm <- point_profiles_ctfm |>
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

# let's just focus on 1 flight
trj_adsb_ftfm <- point_profiles_ftfm %>%
  dplyr::filter(
    flight_id == 287510362
  )


trrrj::plot_flight_horizontal(trj_adsb_ftfm, bbox = europe)
trrrj::plot_flight_vertical_distance(trrrj::cumulative_distance(trj_adsb_ftfm))
trrrj::cumulative_distance(trj_adsb_ftfm %>% filter(altitude > 0))


plot_flight_3d <- function(profiles, id) {
  trj <- profiles |>
    purrr::imap(\(df, name) {
      df |>
        ungroup() |>
        filter(flight_id == id) |>
        arrange(timestamp) |>
        mutate(profile = name)
    }) |>
    bind_rows()

  if (nrow(trj) == 0) {
    stop("No rows found for flight_id ", id)
  }

  plot_ly(
    trj,
    x = ~longitude,
    y = ~latitude,
    z = ~altitude,
    color = ~profile,
    type = "scatter3d",
    mode = "lines",
    line = list(width = 4)
  ) |>
    layout(
      title = paste("Flight", id),
      scene = list(
        xaxis = list(title = "Longitude"),
        yaxis = list(title = "Latitude"),
        zaxis = list(title = "Altitude (FL)")
      )
    )
}

plot_flight_3d(
  list(CTFM = point_profiles_ctfm, FTFM = point_profiles_ftfm),
  287510367
)

# Plot all flights that pass through a box in 3D
plot_box_3d <- function(data, box, alt = c(-Inf, Inf), clip = FALSE) {
  data <- ungroup(data)

  inside <- data |>
    filter(
      between(longitude, box[["left"]], box[["right"]]),
      between(latitude, box[["bottom"]], box[["top"]]),
      between(altitude, alt[1], alt[2])
    )

  ids <- distinct(inside, flight_id)$flight_id
  if (length(ids) == 0) {
    stop("No flights pass through this box")
  }

  trj <- if (clip) inside else filter(data, flight_id %in% ids)
  trj <- arrange(trj, flight_id, timestamp)

  plot_ly(
    trj,
    x = ~longitude,
    y = ~latitude,
    z = ~altitude,
    split = ~flight_id,
    type = "scatter3d",
    mode = "lines",
    line = list(width = 2)
  ) |>
    layout(
      title = paste(length(ids), "flights through box"),
      scene = list(
        xaxis = list(title = "Longitude"),
        yaxis = list(title = "Latitude"),
        zaxis = list(title = "Altitude (FL)")
      )
    )
}

smallbox <- c(left = 10, bottom = 45, right = 12, top = 48)
# plot_box_3d(point_profiles_ctfm, smallbox)
plot_box_3d(point_profiles_ftfm, smallbox, alt = c(200, 400), clip = TRUE)


# Plot time series of all flights that pass during a given segment of time in a box in 3D
plot_time_3d <- function(
  data,
  time1,
  time2,
  box,
  alt = c(-Inf, Inf),
  clip = FALSE
) {
  data <- ungroup(data)

  inside <- data |>
    filter(
      between(longitude, box[["left"]], box[["right"]]),
      between(latitude, box[["bottom"]], box[["top"]]),
      between(altitude, alt[1], alt[2]),
      between(
        timestamp,
        as.POSIXct(time1, tz = "UTC"),
        as.POSIXct(time2, tz = "UTC")
      )
    )

  ids <- distinct(inside, flight_id)$flight_id
  if (length(ids) == 0) {
    stop("No flights pass through this box")
  }

  trj <- if (clip) inside else filter(data, flight_id %in% ids)
  trj <- arrange(trj, flight_id, timestamp)

  plot_ly(
    trj,
    x = ~longitude,
    y = ~latitude,
    z = ~altitude,
    split = ~flight_id,
    type = "scatter3d",
    mode = "lines",
    line = list(width = 2)
  ) |>
    layout(
      title = paste(length(ids), "flights through box"),
      scene = list(
        xaxis = list(title = "Longitude"),
        yaxis = list(title = "Latitude"),
        zaxis = list(title = "Altitude (FL)")
      )
    )
}

plot_time_3d(
  point_profiles_ftfm,
  "2025-07-12 14:00:00",
  "2025-07-12 14:33:00",
  smallbox,
  alt = c(200, 400),
  clip = TRUE
)


library(fs)
library(tidyverse)
library(trrrj)
library(sf)
library(rnaturalearth)

base_dir <- "C:/Users/mboyadzh/EUROCONTROL/ECTL - Performance Review Unit - Complexity/1_Legacy/1_Processing/version testing/kaos/complexity_validation_tests/Data/Airspace" |>
  normalizePath(mustWork = TRUE)
file_asp <- "airspace_prisme_447.prisme"

asp <- paste0(base_dir, "/", file_asp) |>
  readr::read_lines() |>
  filter(row_number() == 1) |>
  parse_airspace_prisme()
plot(asp)

world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")

bbox <- c(
  left = -8.964844,
  bottom = 40.580585,
  right = 11.953125,
  top = 60.052490
)
asp |>
  filter(str_ends(unit, "EKDKCTA")) |>
  # filter(str_detect(airspace, "LWSSUE1")) |>
  ggplot2::ggplot() +
  ggplot2::geom_sf(data = world, fill = "green") +
  geom_sf(color = "red", alpha = 0.5) +
  ggplot2::coord_sf(
    xlim = c(bbox["left"], bbox["right"]),
    ylim = c(bbox["bottom"], bbox["top"]),
    expand = TRUE
  )

geom_flight_horizontal(data = poss, shape = shape, ...) +
  ggplot2::coord_sf(
    xlim = c(bbox["left"], bbox["right"]),
    ylim = c(bbox["bottom"], bbox["top"]),
    expand = TRUE
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    panel.background = ggplot2::element_rect(fill = "aliceblue"),
    legend.position = legend.position
  )
