# Helper functions for four_flow_situations.qmd.
# Needs dplyr and plotly to be loaded first.

# ---- build-segments ----
build_segments <- function(data, box, window, alt = c(-Inf, Inf)) {
  tw <- as.POSIXct(window, tz = "UTC")
  kx <- 111.2 * cos(mean(c(box[["bottom"]], box[["top"]])) * pi / 180)
  ky <- 111.2
  kz <- 0.03048 # flight level (100 ft) to km

  data |>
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
}

# ---- find-flows ----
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

# ---- measure-flow ----
measure_flow <- function(seg) {
  U <- cbind(seg$u, seg$v, seg$w)
  mean_vec <- colMeans(U)
  lambda <- eigen(
    crossprod(U) / nrow(U),
    symmetric = TRUE,
    only.values = TRUE
  )$values

  fl <- find_flows(seg$u, seg$v)
  flows <- lapply(sort(unique(na.omit(fl$labels))), \(k) {
    idx <- which(fl$labels == k)
    m <- colMeans(U[idx, , drop = FALSE])
    list(
      dir = m / sqrt(sum(m^2)),
      pos = c(mean(seg$x[idx]), mean(seg$y[idx]), mean(seg$z[idx])),
      heading = (atan2(m[1], m[2]) * 180 / pi) %% 360,
      share = length(idx) / nrow(seg)
    )
  })
  flows <- flows[order(-vapply(flows, `[[`, numeric(1), "share"))]

  list(
    n = nrow(seg),
    flights = n_distinct(seg$flight_id),
    U = U,
    mean_vec = mean_vec,
    R = sqrt(sum(mean_vec^2)),
    origin = c(mean(seg$x), mean(seg$y), mean(seg$z)),
    lambda = lambda,
    h_lambda = fl$h_lambda,
    type = fl$type,
    flows = flows
  )
}

measure_row <- function(m, situation = NA_character_) {
  data.frame(
    situation = situation,
    segments = m$n,
    flights = m$flights,
    R = m$R,
    lambda1 = m$lambda[1],
    lambda2 = m$lambda[2],
    lambda3 = m$lambda[3],
    horizontal_lambda1 = m$h_lambda[1],
    lambda_diff = m$lambda[1] - m$lambda[2]
  )
}

# ---- text-helpers ----
fmt <- function(x, digits = 2) formatC(x, format = "f", digits = digits)

# Text for a flight-level band c(lower, upper); -Inf / Inf mean no limit
alt_label <- function(alt) {
  if (!is.finite(alt[1]) && !is.finite(alt[2])) {
    "all altitudes"
  } else if (!is.finite(alt[1])) {
    paste0("up to FL", alt[2])
  } else if (!is.finite(alt[2])) {
    paste0("FL", alt[1], " and above")
  } else {
    paste0("FL", alt[1], " to FL", alt[2])
  }
}

sector_labels <- paste0(seq(0, 315, 45), "-", seq(45, 360, 45))

sector_counts <- function(seg) {
  h <- (atan2(seg$u, seg$v) * 180 / pi) %% 360
  table(cut(h, seq(0, 360, 45), right = FALSE, labels = sector_labels))
}

top_share <- function(seg) max(sector_counts(seg)) / nrow(seg)

# Lower and upper heading (degrees) of the busiest 45-degree sector
top_sector_range <- function(seg) {
  k <- which.max(sector_counts(seg))
  c((k - 1) * 45, k * 45)
}

n_sectors <- function(seg, min_share = 0.05) {
  sum(sector_counts(seg) / nrow(seg) >= min_share)
}

heading_gap <- function(m) {
  d <- abs(m$flows[[1]]$heading - m$flows[[2]]$heading)
  min(d, 360 - d)
}

describe_flows <- function(m) {
  paste(
    vapply(
      seq_along(m$flows),
      \(i) {
        sprintf(
          "flow %d at heading %.0f\u00b0 (%.0f%% of segments)",
          i,
          m$flows[[i]]$heading,
          100 * m$flows[[i]]$share
        )
      },
      character(1)
    ),
    collapse = "; "
  )
}

# ---- plot-helpers ----
unit_rows <- function(m) m / sqrt(rowSums(m^2))

cross_rows <- function(a, b) {
  cbind(
    a[, 2] * b[, 3] - a[, 3] * b[, 2],
    a[, 3] * b[, 1] - a[, 1] * b[, 3],
    a[, 1] * b[, 2] - a[, 2] * b[, 1]
  )
}

# Arrow polylines (shaft + 4 barbs): 10 rows per arrow, the last one NA to break the line
arrow_points <- function(P0, D, len, head_len = NULL, head_w = NULL) {
  P0 <- matrix(P0, ncol = 3)
  D <- matrix(D, ncol = 3)
  n <- nrow(D)
  # One length per arrow; a single number is repeated for all arrows
  len <- rep_len(len, n)
  if (is.null(head_len)) {
    head_len <- 0.125 * len
  }
  if (is.null(head_w)) {
    head_w <- 0.04 * len
  }
  P1 <- P0 + len * D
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

# ---- plot-situation ----
plot_situation <- function(
  seg,
  m,
  box,
  window,
  alt = c(-Inf, Inf),
  alt_text = NULL,
  L = 8,
  bin_deg = 10,
  height = 650
) {
  heading <- (atan2(seg$u, seg$v) * 180 / pi) %% 360
  breaks <- seq(0, 360, by = bin_deg)
  counts <- as.integer(table(cut(
    heading,
    breaks,
    right = FALSE,
    include.lowest = TRUE
  )))
  centres <- breaks[-length(breaks)] + bin_deg / 2

  # Blue arrows span the whole segment (true length in km); heads are capped so long legs stay readable
  seg_pts <- arrow_points(
    cbind(seg$x, seg$y, seg$z),
    m$U,
    seg$dist_km,
    head_len = pmin(0.125 * seg$dist_km, 1),
    head_w = pmin(0.04 * seg$dist_km, 0.35)
  )
  mean_pts <- arrow_points(m$origin, m$mean_vec / m$R, L)
  hover <- rep(
    sprintf("flight %s<br>speed %.0f kt", seg$flight_id, seg$speed_kt),
    each = 10
  )

  fig <- plot_ly(height = height) |>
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
        m$n,
        m$lambda[1],
        m$lambda[2],
        m$lambda[3]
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
      name = sprintf("mean direction (R = %.2f)", m$R)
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

  for (i in seq_along(m$flows)) {
    f <- m$flows[[i]]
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

  fig |>
    add_tensor_axes(m$U, origin = m$origin, L = L) |>
    layout(
      title = sprintf(
        "%d flights, %d segments<br>box %.2f to %.2f E, %.2f to %.2f N<br>%s to %s UTC, %s",
        m$flights,
        m$n,
        box[["left"]],
        box[["right"]],
        box[["bottom"]],
        box[["top"]],
        window[1],
        window[2],
        if (is.null(alt_text)) alt_label(alt) else alt_text
      ),
      legend = list(orientation = "h", y = -0.05),
      scene = list(
        domain = list(x = c(0, 0.62), y = c(0, 1)),
        xaxis = list(title = sprintf("East (km from %.2f E)", box[["left"]])),
        yaxis = list(
          title = sprintf("North (km from %.2f N)", box[["bottom"]])
        ),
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
          "Heading histogram<br>detected: %s<br>(horizontal \u03bb1 = %.2f)",
          m$type,
          m$h_lambda[1]
        )
      ))
    )
}

# ---- band-helpers ----
# A band is list(label = "...", alt = c(lower, upper)) in flight levels.

# The plot for one box and band, or a short note if there are too few segments
plot_band <- function(seg, m, box, window, band, min_seg = 10) {
  if (is.null(m)) {
    return(htmltools::tags$p(htmltools::tags$em(sprintf(
      "Not enough segments in this band (%d, at least %d are needed) to compute the measures or draw the plot.",
      nrow(seg),
      min_seg
    ))))
  }
  plot_situation(seg, m, box, window, alt = band$alt, alt_text = band$label)
}

# One row per band for one box: counts and measures (NA where the band was skipped)
band_rows <- function(segs_by_band, meas_by_band, nm, bands) {
  rows <- lapply(names(bands), function(b) {
    s <- segs_by_band[[b]][[nm]]
    m <- meas_by_band[[b]][[nm]]
    if (is.null(m)) {
      r <- data.frame(
        band = bands[[b]]$label,
        segments = nrow(s),
        flights = n_distinct(s$flight_id),
        R = NA_real_,
        lambda1 = NA_real_,
        lambda2 = NA_real_,
        lambda3 = NA_real_,
        horizontal_lambda1 = NA_real_,
        lambda_diff = NA_real_
      )
    } else {
      r <- measure_row(m, bands[[b]]$label)
      names(r)[1] <- "band"
    }
    r
  })
  out <- do.call(rbind, rows)
  rownames(out) <- names(bands)
  out
}

# Segments per 45-degree heading sector, one row per band
sector_rows <- function(segs_by_band, nm, bands) {
  counts <- do.call(
    rbind,
    lapply(names(bands), function(b) {
      as.integer(sector_counts(segs_by_band[[b]][[nm]]))
    })
  )
  colnames(counts) <- sector_labels
  data.frame(
    Band = vapply(bands, function(b) b$label, character(1)),
    counts,
    check.names = FALSE,
    row.names = NULL
  )
}
