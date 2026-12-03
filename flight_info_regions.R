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


day <- as.Date("2025-07-12")

ftfm_day <- point_profiles_ftfm |>
  ungroup() |>
  filter(as.Date(TIME_OVER) == day)

spain_ids <- ftfm_day |>
  filter(
    between(LONGITUDE, spain[["left"]], spain[["right"]]),
    between(LATITUDE, spain[["bottom"]], spain[["top"]])
  ) |>
  distinct(FLIGHT_ID)

spain_flights <- ftfm_day |>
  filter(FLIGHT_ID %in% spain_ids$FLIGHT_ID) |>
  collect()

write_parquet(spain_flights, "spain_flights_2025-07-12.parquet")
