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


europe <- c(left = 5, bottom = 35, right = 30, top = 52)
spain <- c(left = -9, bottom = 36, right = 3, top = 44)

# let's just focus on 1 flight
trj_adsb_ftfm <- point_profiles_ftfm |>
  dplyr::filter(
    flight_id == 287510366
  )


trrrj::plot_flight_horizontal(trj_adsb_ftfm, bbox = europe)
trrrj::plot_flight_vertical_distance(trrrj::cumulative_distance(trj_adsb_ftfm))
trrrj::cumulative_distance(trj_adsb_ftfm %>% filter(altitude > 0))


# Plot a single flight in 3D by using ID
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
  list(FTFM = point_profiles_ftfm),
  c(287510367)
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

smallbox <- c(left = 10, bottom = 45, right = 11, top = 46)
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
      title = paste(
        length(ids),
        "Flights through box with coordinates",
        paste0(
          "(",
          box[["left"]],
          ", ",
          box[["bottom"]],
          ", ",
          box[["right"]],
          ", ",
          box[["top"]],
          ")"
        ),
        " with altitude range c(",
        alt[1],
        ", ",
        alt[2],
        ") and time range c(",
        time1,
        ", ",
        time2,
        ")"
      ),
      scene = list(
        xaxis = list(title = "Longitude"),
        yaxis = list(title = "Latitude"),
        zaxis = list(title = "Altitude (FL)")
      )
    )
}

plot_time_3d(
  point_profiles_ftfm,
  "2025-07-12 08:00:00",
  "2025-07-12 23:33:00",
  smallbox,
  alt = c(200, 400),
  clip = TRUE
)


library(dplyr)
library(plotly)

unit_rows <- function(m) m / sqrt(rowSums(m^2))

cross_rows <- function(a, b) {
  cbind(
    a[, 2] * b[, 3] - a[, 3] * b[, 2],
    a[, 3] * b[, 1] - a[, 1] * b[, 3],
    a[, 1] * b[, 2] - a[, 2] * b[, 1]
  )
}

# Arrow polylines (shaft plus 4 barbs), 10 rows per arrow, last row NA to break the line
arrow_points <- function(
  P0,
  D,
  len,
  head_len = 0.125 * len,
  head_w = 0.04 * len
) {
  P0 <- matrix(P0, ncol = 3)
  D <- matrix(D, ncol = 3)
  n <- nrow(D)

  P1 <- P0 + len * D
  base <- P1 - head_len * D

  # Reference axis for the barb plane; use x instead of z for near-vertical arrows
  ref <- matrix(c(0, 0, 1), n, 3, byrow = TRUE)
  vertical <- abs(D[, 3]) > 0.95
  ref[vertical, 1] <- 1
  ref[vertical, 3] <- 0
  p1 <- unit_rows(cross_rows(D, ref))
  p2 <- unit_rows(cross_rows(D, p1))

  pts <- array(NA_real_, c(10, n, 3))
  pts[1, , ] <- P0
  pts[2, , ] <- P1
  pts[3, , ] <- base + head_w * p1
  pts[4, , ] <- P1
  pts[5, , ] <- base - head_w * p1
  pts[6, , ] <- P1
  pts[7, , ] <- base + head_w * p2
  pts[8, , ] <- P1
  pts[9, , ] <- base - head_w * p2
  matrix(pts, ncol = 3)
}

plot_box_vectors_3d <- function(
  data,
  box,
  time1,
  time2,
  alt = c(-Inf, Inf),
  L = 8
) {
  tw <- as.POSIXct(c(time1, time2), tz = "UTC")
  kx <- 111.2 * cos(mean(c(box[["bottom"]], box[["top"]])) * pi / 180)
  ky <- 111.2
  kz <- 0.03048 # FL (100 ft) to km

  seg <- data |>
    ungroup() |>
    arrange(flight_id, timestamp) |>
    group_by(flight_id) |>
    mutate(
      lon1 = lead(longitude),
      lat1 = lead(latitude),
      alt1 = lead(altitude),
      t1 = lead(timestamp)
    ) |>
    ungroup() |>
    filter(
      !is.na(t1),
      between(longitude, box[["left"]], box[["right"]]),
      between(latitude, box[["bottom"]], box[["top"]]),
      between(altitude, alt[1], alt[2]),
      between(timestamp, tw[1], tw[2])
    ) |>
    transmute(
      flight_id,
      x = (longitude - box[["left"]]) * kx,
      y = (latitude - box[["bottom"]]) * ky,
      z = altitude * kz,
      u = (lon1 - longitude) * kx,
      v = (lat1 - latitude) * ky,
      w = (alt1 - altitude) * kz,
      dist_km = sqrt(u^2 + v^2 + w^2),
      hours = as.numeric(difftime(t1, timestamp, units = "hours")),
      speed_kt = dist_km / hours / 1.852
    ) |>
    filter(dist_km > 0, hours > 0) |>
    mutate(u = u / dist_km, v = v / dist_km, w = w / dist_km)

  if (nrow(seg) == 0) {
    stop("No segments in this box and time window")
  }

  mean_vec <- c(mean(seg$u), mean(seg$v), mean(seg$w))
  coherence <- sqrt(sum(mean_vec^2))
  origin <- c(mean(seg$x), mean(seg$y), mean(seg$z))

  seg_pts <- arrow_points(
    cbind(seg$x, seg$y, seg$z),
    cbind(seg$u, seg$v, seg$w),
    L / 4
  )
  mean_pts <- arrow_points(origin, mean_vec / coherence, L)
  hover <- rep(
    sprintf("flight %s<br>speed %.0f kt", seg$flight_id, seg$speed_kt),
    each = 10
  )

  plot_ly() |>
    add_trace(
      x = seg_pts[, 1],
      y = seg_pts[, 2],
      z = seg_pts[, 3],
      type = "scatter3d",
      mode = "lines",
      line = list(width = 3, color = "steelblue"),
      text = hover,
      hoverinfo = "text",
      name = "segments"
    ) |>
    add_trace(
      x = mean_pts[, 1],
      y = mean_pts[, 2],
      z = mean_pts[, 3],
      type = "scatter3d",
      mode = "lines",
      line = list(width = 10, color = "red"),
      hoverinfo = "none",
      name = sprintf("mean direction (length %.2f)", coherence)
    ) |>
    layout(
      title = paste0(
        n_distinct(seg$flight_id),
        " flights, ",
        nrow(seg),
        " segments\n",
        time1,
        " to ",
        time2,
        " UTC"
      ),
      scene = list(
        xaxis = list(title = "East (km)"),
        yaxis = list(title = "North (km)"),
        zaxis = list(title = "Altitude (km)"),
        aspectmode = "data"
      )
    )
}

smallbox <- c(left = 12.5, bottom = 45.2, right = 12.75, top = 45.45)

fig <- plot_box_vectors_3d(
  d,
  smallbox,
  "2025-07-15 08:15:00",
  "2025-07-15 09:30:00"
)

out <- "vectors_mean_3d.html"
htmlwidgets::saveWidget(fig, out, selfcontained = TRUE)
browseURL(out)


smallbox <- c(left = 12, bottom = 50, right = 13, top = 52)
fig <- plot_box_vectors_3d(
  d,
  smallbox,
  "2025-07-14 08:00:00",
  "2025-07-14 08:30:00"
)
htmlwidgets::saveWidget(fig, "vectors_mean_3d.html", selfcontained = TRUE)
browseURL("vectors_mean_3d.html")


# Plot orientation tensor and mean vector in 3D

# ---- geometry helpers --------------------------------------------------------
unit_rows <- function(m) m / sqrt(rowSums(m^2))

cross_rows <- function(a, b) {
  cbind(
    a[, 2] * b[, 3] - a[, 3] * b[, 2],
    a[, 3] * b[, 1] - a[, 1] * b[, 3],
    a[, 1] * b[, 2] - a[, 2] * b[, 1]
  )
}

# Arrow polylines (shaft + 4 barbs), 10 rows per arrow, last row NA to break the line
arrow_points <- function(
  P0,
  D,
  len,
  head_len = NULL,
  head_w = NULL
) {
  P0 <- matrix(P0, ncol = 3)
  D <- matrix(D, ncol = 3)
  n <- nrow(D)
  len <- matrix(rep_len(len, n), n, 1) # one length per arrow
  if (is.null(head_len)) {
    head_len <- 0.125 * len[, 1]
  }
  if (is.null(head_w)) {
    head_w <- 0.04 * len[, 1]
  }
  P1 <- P0 + len[, 1] * D
  base <- P1 - head_len * D
  ref <- matrix(c(0, 0, 1), n, 3, byrow = TRUE)
  vertical <- abs(D[, 3]) > 0.95
  ref[vertical, 1] <- 1
  ref[vertical, 3] <- 0
  p1 <- unit_rows(cross_rows(D, ref))
  p2 <- unit_rows(cross_rows(D, p1))
  pts <- array(NA_real_, c(10, n, 3))
  pts[1, , ] <- P0
  pts[2, , ] <- P1
  pts[3, , ] <- base + head_w * p1
  pts[4, , ] <- P1
  pts[5, , ] <- base - head_w * p1
  pts[6, , ] <- P1
  pts[7, , ] <- base + head_w * p2
  pts[8, , ] <- P1
  pts[9, , ] <- base - head_w * p2
  matrix(pts, ncol = 3)
}

# ---- main-flow detection, compute the orientation tensor from unit directional vectors -----------------------------------------------------
# Horizontal lambda1 >= single_axis: one axis (split in two directions if both have
# >= min_share of segments). Otherwise: two flows by 2-means on horizontal headings.
find_flows <- function(u, v, single_axis = 0.85, min_share = 0.15) {
  H <- cbind(u, v) / sqrt(u^2 + v^2)
  ok <- is.finite(H[, 1])
  Hk <- H[ok, , drop = FALSE]
  ev <- eigen(crossprod(Hk) / nrow(Hk), symmetric = TRUE)

  lab <- rep(NA_integer_, nrow(H))
  if (ev$values[1] >= single_axis) {
    side <- as.integer(Hk %*% ev$vectors[, 1] <= 0) + 1L
    two_dir <- all(tabulate(side, 2) / length(side) >= min_share)
    lab[ok] <- if (two_dir) side else 1L
    type <- if (two_dir) "one axis, two directions" else "one flow"
  } else {
    set.seed(5831)
    lab[ok] <- kmeans(Hk, centers = 2, nstart = 20)$cluster
    type <- "two flows"
  }
  list(labels = lab, type = type, h_lambda = ev$values)
}

# ---- orientation tensor axes as plotly lines ---------------------------------
add_tensor_axes <- function(
  fig,
  U,
  origin,
  L = 8,
  n_axes = 2,
  colours = c("black", "grey40", "grey70")
) {
  e <- eigen(crossprod(U) / nrow(U), symmetric = TRUE)
  for (k in seq_len(n_axes)) {
    ax <- e$vectors[, k]
    half <- L * e$values[k]
    p <- rbind(origin - half * ax, origin + half * ax)
    nm <- sprintf(
      "tensor axis %d: \u03bb = %.2f, heading %.0f\u00b0, tilt %.1f\u00b0",
      k,
      e$values[k],
      (atan2(ax[1], ax[2]) * 180 / pi) %% 180,
      asin(abs(ax[3])) * 180 / pi
    )
    fig <- add_trace(
      fig,
      x = p[, 1],
      y = p[, 2],
      z = p[, 3],
      type = "scatter3d",
      mode = "lines",
      line = list(width = 8, color = colours[k], dash = "dash"),
      hoverinfo = "none",
      name = nm
    )
  }
  fig
}

flow_colours <- c("darkorange", "forestgreen")

# ---- main function -----------------------------------------------------------
plot_box_vectors_3d <- function(
  data,
  box,
  time1,
  time2,
  alt = c(-Inf, Inf),
  L = 8,
  bin_deg = 10,
  n_axes = 2,
  same_dir_deg = 5
) {
  tw <- as.POSIXct(c(time1, time2), tz = "UTC")
  kx <- 111.2 * cos(mean(c(box[["bottom"]], box[["top"]])) * pi / 180)
  ky <- 111.2
  kz <- 0.03048 # FL (100 ft) to km

  seg <- data |>
    ungroup() |>
    arrange(flight_id, timestamp) |>
    group_by(flight_id) |>
    mutate(
      lon1 = lead(longitude),
      lat1 = lead(latitude),
      alt1 = lead(altitude),
      t1 = lead(timestamp)
    ) |>
    ungroup() |>
    filter(
      !is.na(t1),
      between(longitude, box[["left"]], box[["right"]]),
      between(latitude, box[["bottom"]], box[["top"]]),
      between(altitude, alt[1], alt[2]),
      between(timestamp, tw[1], tw[2])
    ) |>
    transmute(
      flight_id,
      timestamp,
      t1,
      x = (longitude - box[["left"]]) * kx,
      y = (latitude - box[["bottom"]]) * ky,
      z = altitude * kz,
      u = (lon1 - longitude) * kx,
      v = (lat1 - latitude) * ky,
      w = (alt1 - altitude) * kz,
      dist_km = sqrt(u^2 + v^2 + w^2),
      hours = as.numeric(difftime(t1, timestamp, units = "hours")),
      speed_kt = dist_km / hours / 1.852
    ) |>
    filter(dist_km > 0, hours > 0) |>
    mutate(u = u / dist_km, v = v / dist_km, w = w / dist_km)
  # Flag a segment that continues the previous one in the same direction
  seg <- seg |>
    group_by(flight_id) |>
    mutate(
      same_dir = timestamp == dplyr::lag(t1) &
        (u * dplyr::lag(u) + v * dplyr::lag(v) + w * dplyr::lag(w)) >
          cos(same_dir_deg * pi / 180),
      same_dir = coalesce(same_dir, FALSE)
    ) |>
    ungroup()

  if (nrow(seg) == 0) {
    stop("No segments in this box and time window")
  }

  U <- cbind(seg$u, seg$v, seg$w)
  Ut <- U[!seg$same_dir, , drop = FALSE]
  mean_vec <- colMeans(U)
  coherence <- sqrt(sum(mean_vec^2))
  origin <- c(mean(seg$x), mean(seg$y), mean(seg$z))
  lambda <- eigen(
    crossprod(Ut) / nrow(Ut),
    symmetric = TRUE,
    only.values = TRUE
  )$values

  # Heading histogram (compass)
  heading <- (atan2(seg$u, seg$v) * 180 / pi) %% 360
  breaks <- seq(0, 360, by = bin_deg)
  counts <- as.integer(table(cut(
    heading,
    breaks,
    right = FALSE,
    include.lowest = TRUE
  )))
  centres <- breaks[-length(breaks)] + bin_deg / 2

  # Main flows
  fl <- find_flows(seg$u, seg$v)
  flows <- lapply(sort(unique(na.omit(fl$labels))), \(k) {
    idx <- which(fl$labels == k)
    m <- colMeans(U[idx, , drop = FALSE])
    list(
      dir = m / sqrt(sum(m^2)),
      pos = c(mean(seg$x[idx]), mean(seg$y[idx]), mean(seg$z[idx])),
      heading = (atan2(m[1], m[2]) * 180 / pi) %% 360,
      climb_deg = asin(m[3] / sqrt(sum(m^2))) * 180 / pi,
      share = length(idx) / nrow(seg)
    )
  })
  flows <- flows[order(-vapply(flows, `[[`, 1, "share"))]

  seg_pts <- arrow_points(cbind(seg$x, seg$y, seg$z), U, seg$dist_km)
  mean_pts <- arrow_points(origin, mean_vec / coherence, L)
  hover <- rep(
    sprintf("flight %s<br>speed %.0f kt", seg$flight_id, seg$speed_kt),
    each = 10
  )

  fig <- plot_ly() |>
    add_trace(
      x = seg_pts[, 1],
      y = seg_pts[, 2],
      z = seg_pts[, 3],
      type = "scatter3d",
      mode = "lines",
      line = list(width = 3, color = "steelblue"),
      text = hover,
      hoverinfo = "text",
      name = sprintf(
        "segments (N = %d; \u03bb1 = %.2f, \u03bb2 = %.2f, \u03bb3 = %.3f)",
        nrow(seg),
        lambda[1],
        lambda[2],
        lambda[3]
      )
    ) |>
    add_trace(
      x = mean_pts[, 1],
      y = mean_pts[, 2],
      z = mean_pts[, 3],
      type = "scatter3d",
      mode = "lines",
      line = list(width = 10, color = "red"),
      hoverinfo = "none",
      name = sprintf("mean direction (R = %.2f)", coherence)
    ) |>
    add_trace(
      r = counts,
      theta = centres,
      width = bin_deg,
      type = "barpolar",
      subplot = "polar",
      marker = list(
        color = "steelblue",
        line = list(color = "white", width = 1)
      ),
      hovertemplate = "heading %{theta}\u00b0<br>%{r} segments<extra></extra>",
      showlegend = FALSE
    )

  for (i in seq_along(flows)) {
    f <- flows[[i]]
    pts <- arrow_points(f$pos, f$dir, L * 0.9)
    nm <- sprintf(
      "flow %d: heading %.0f\u00b0 (%.0f%% of segments)",
      i,
      f$heading,
      100 * f$share
    )
    fig <- fig |>
      add_trace(
        x = pts[, 1],
        y = pts[, 2],
        z = pts[, 3],
        type = "scatter3d",
        mode = "lines",
        line = list(width = 7, color = flow_colours[i]),
        hoverinfo = "none",
        name = nm,
        legendgroup = nm
      ) |>
      add_trace(
        r = c(0, max(counts)),
        theta = c(f$heading, f$heading),
        type = "scatterpolar",
        mode = "lines",
        subplot = "polar",
        line = list(width = 4, color = flow_colours[i]),
        hoverinfo = "none",
        name = nm,
        legendgroup = nm,
        showlegend = FALSE
      )
  }

  fig <- fig |>
    add_tensor_axes(Ut, origin = origin, L = L, n_axes = n_axes) |>
    layout(
      title = paste0(
        n_distinct(seg$flight_id),
        " flights, ",
        nrow(seg),
        " segments\n",
        time1,
        " to ",
        time2,
        " UTC"
      ),
      legend = list(orientation = "h", y = -0.05),
      scene = list(
        domain = list(x = c(0, 0.62), y = c(0, 1)),
        xaxis = list(title = "East (km)"),
        yaxis = list(title = "North (km)"),
        zaxis = list(title = "Altitude (km)"),
        aspectmode = "data"
      ),
      polar = list(
        domain = list(x = c(0.68, 1), y = c(0.2, 0.8)),
        angularaxis = list(
          rotation = 90,
          direction = "clockwise",
          tickvals = seq(0, 315, 45),
          ticktext = c(
            "N 0",
            "NE 45",
            "E 90",
            "SE 135",
            "S 180",
            "SW 225",
            "W 270",
            "NW 315"
          )
        ),
        radialaxis = list(title = "segments")
      ),
      annotations = list(list(
        x = 0.84,
        y = 0.86,
        xref = "paper",
        yref = "paper",
        showarrow = FALSE,
        text = sprintf(
          "Heading histogram<br>detected: %s (horizontal \u03bb1 = %.2f)",
          fl$type,
          fl$h_lambda[1]
        )
      ))
    )

  attr(fig, "flows") <- list(
    type = fl$type,
    h_lambda = fl$h_lambda,
    flows = flows
  )
  fig
}

# ---- run ---------------------------------------------------------------------
smallbox <- c(left = 14.20, bottom = 35.80, right = 14.50, top = 36.00)
d <- ungroup(point_profiles_ftfm)
if ("TIME_OVER" %in% names(d)) {
  d <- rename(
    d,
    timestamp = TIME_OVER,
    longitude = LONGITUDE,
    latitude = LATITUDE,
    altitude = FLIGHT_LEVEL,
    flight_id = FLIGHT_ID
  )
}

fig <- plot_box_vectors_3d(
  d,
  smallbox,
  "2025-07-14 12:30:00",
  "2025-07-14 12:45:00"
)

out <- "vectors_mean_3d.html"
htmlwidgets::saveWidget(fig, out, selfcontained = TRUE)
browseURL(out)

# test <- point_profiles_ftfm |>
#   ungroup() |>
#   arrange(flight_id, timestamp) |>
#   group_by(flight_id) |>
#   mutate(
#     lon1 = lead(longitude),
#     lat1 = lead(latitude),
#     alt1 = lead(altitude),
#     t1 = lead(timestamp)
#   ) |>
#   ungroup() |>
#   filter(
#     !is.na(t1),
#     between(longitude, box[["left"]], box[["right"]]),
#     between(latitude, box[["bottom"]], box[["top"]]),
#     between(altitude, alt[1], alt[2]),
#     between(timestamp, tw[1], tw[2])
#   ) |>
#   transmute(
#     flight_id,
#     x = (longitude - box[["left"]]) * kx,
#     y = (latitude - box[["bottom"]] * ky,
#     z = altitude * kz,
#     u = (lon1 - longitude) * kx,
#     v = (lat1 - latitude) * ky,
#     w = (alt1 - altitude) * kz,
#     dist_km = sqrt(u^2 + v^2 + w^2),
#     hours = as.numeric(difftime(t1, timestamp, units = "hours")),
#     speed_kt = dist_km / hours / 1.852
#   ) |>
#   filter(dist_km > 0, hours > 0) |>
#   mutate(u = u / dist_km, v = v / dist_km, w = w / dist_km)

# if (nrow(test) == 0) {
#   stop("No segments in this box and time window")
# }

# test1 <- point_profiles_ftfm |>
#   ungroup() |>
#   arrange(flight_id, timestamp) |>
#   group_by(flight_id) |>
#   mutate(
#     lon1 = lead(longitude),
#     lat1 = lead(latitude),
#     alt1 = lead(altitude),
#     t1 = lead(timestamp)
#   )

# alt <- c(-Inf, Inf)
# box <- smallbox
# tw <- as.POSIXct(c("2025-07-14 08:00:00", "2025-07-14 12:00:00"), tz = "UTC")
# test2 <- point_profiles_ftfm |>
#   ungroup() |>
#   arrange(flight_id, timestamp) |>
#   group_by(flight_id) |>
#   mutate(
#     lon1 = lead(longitude),
#     lat1 = lead(latitude),
#     alt1 = lead(altitude),
#     t1 = lead(timestamp)
#   ) |>
#   ungroup() |>
#   filter(
#     !is.na(t1),
#     between(longitude, box[["left"]], box[["right"]]),
#     between(latitude, box[["bottom"]], box[["top"]]),
#     between(altitude, alt[1], alt[2]),
#     between(timestamp, tw[1], tw[2])
#   )

# test3 <- point_profiles_ftfm |>
#   ungroup() |>
#   arrange(flight_id, timestamp) |>
#   group_by(flight_id) |>
#   mutate(
#     lon1 = lead(longitude),
#     lat1 = lead(latitude),
#     alt1 = lead(altitude),
#     t1 = lead(timestamp)
#   ) |>
#   ungroup() |>
#   filter(
#     !is.na(t1),
#     between(longitude, box[["left"]], box[["right"]]),
#     between(latitude, box[["bottom"]], box[["top"]]),
#     between(altitude, alt[1], alt[2]),
#     between(timestamp, tw[1], tw[2])
#   ) |>
#   transmute(
#     flight_id,
#     x = (longitude - box[["left"]]) * kx,
#     y = (latitude - box[["bottom"]]) * ky,
#     z = altitude * kz,
#     u = (lon1 - longitude) * kx,
#     v = (lat1 - latitude) * ky,
#     w = (alt1 - altitude) * kz,
#     dist_km = sqrt(u^2 + v^2 + w^2),
#     hours = as.numeric(difftime(t1, timestamp, units = "hours")),
#     speed_kt = dist_km / hours / 1.852
#   ) |>
#   filter(dist_km > 0, hours > 0) |>
#   mutate(u = u / dist_km, v = v / dist_km, w = w / dist_km)
