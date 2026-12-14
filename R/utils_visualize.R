#' Parse custom threshold entries
#'
#' @description `parse_custom_thresh()` splits semicolon-separated threshold
#' values and labels into a data frame, checking that each value is numeric
#' and has a matching label.
#'
#' @param values String. Threshold values separated by semicolons.
#' @param labels String. Threshold labels separated by semicolons.
#'
#' @return A list with `thresh`, a data frame with columns `thresh` and
#' `label` (or `NULL` if both entries are blank), and `error`, a string
#' describing the problem (or `NULL` if the entries are valid).
#'
#' @noRd
parse_custom_thresh <- function(values, labels) {
  split_entries <- function(x) {
    x <- if (is.null(x)) "" else x
    if (trimws(x) == "") {
      return(character(0))
    }
    trimws(strsplit(x, ";", fixed = TRUE)[[1]])
  }

  fail <- function(msg) list(thresh = NULL, error = msg)

  vals <- split_entries(values)
  labs <- split_entries(labels)

  if (length(vals) == 0 && length(labs) == 0) {
    return(list(thresh = NULL, error = NULL))
  }

  if (any(vals == "") || any(labs == "")) {
    return(fail("Remove empty entries between semicolons."))
  }

  num <- suppressWarnings(as.numeric(vals))
  if (any(is.na(num))) {
    return(fail(paste0(
      "Values must be numbers: ",
      paste(vals[is.na(num)], collapse = ", "),
      "."
    )))
  }

  if (length(vals) != length(labs)) {
    return(fail(paste0(
      "Each value needs a label. Found ",
      length(vals), " value(s) and ", length(labs), " label(s)."
    )))
  }

  if (anyDuplicated(labs)) {
    return(fail("Each label must be unique."))
  }

  list(
    thresh = data.frame(thresh = num, label = labs),
    error = NULL
  )
}

#' Show plot errors in the app
#'
#' @description `show_plot_errors()` evaluates a plot expression and passes
#' any error on as a `shiny::safeError()`. Shiny Server sanitizes errors by
#' default, which hides informative MassWateR messages (e.g., unit
#' mismatches) behind a generic message.
#'
#' @param expr Expression that creates a plot.
#'
#' @return The value of `expr`.
#'
#' @noRd
show_plot_errors <- function(expr) {
  tryCatch(
    expr,
    error = function(e) {
      # req() and validate() conditions are handled by shiny as usual
      if (inherits(e, "shiny.silent.error") || inherits(e, "validation")) {
        stop(e)
      }
      stop(shiny::safeError(e))
    }
  )
}

#' Add custom threshold lines to a plot
#'
#' @description `add_custom_thresh()` adds horizontal threshold lines to a
#' MassWateR plot. Line types alternate between dashed and dotted, starting
#' with the MassWateR default color. The color changes after every two
#' lines.
#'
#' @param p A ggplot object.
#' @param thresh Data frame with columns `thresh` and `label`, or `NULL`.
#'
#' @return The ggplot object with threshold lines drawn behind the data.
#'
#' @noRd
add_custom_thresh <- function(p, thresh) {
  if (is.null(thresh) || nrow(thresh) == 0) {
    return(p)
  }

  linetypes <- c("dashed", "dotted")
  colors <- c("tan", "#0072B2", "#D55E00", "#009E73", "#CC79A7", "black")

  n <- nrow(thresh)
  idx <- seq_len(n) - 1
  thresh$linetype <- linetypes[idx %% length(linetypes) + 1]
  thresh$color <- colors[(idx %/% length(linetypes)) %% length(colors) + 1]

  lyr <- ggplot2::geom_hline(
    data = thresh,
    ggplot2::aes(yintercept = .data$thresh, linetype = .data$label),
    linewidth = 0.75,
    color = thresh$color,
    inherit.aes = FALSE
  )

  # draw behind the data, as MassWateR does for its thresholds
  p$layers <- c(list(lyr), p$layers)

  p +
    ggplot2::scale_linetype_manual(
      values = stats::setNames(thresh$linetype, thresh$label),
      breaks = thresh$label
    ) +
    ggplot2::guides(
      linetype = ggplot2::guide_legend(
        order = 1,
        override.aes = list(color = thresh$color, shape = NA)
      )
    ) +
    ggplot2::labs(linetype = NULL)
}

# Seconds per tile to fetch and assemble each basemap, measured in December
# 2026 for 81 tiles at zoom 13. maptiles downloads one tile at a time, and the
# community OpenStreetMap servers are 3 to 5 times slower than the others.
# Basemaps not listed use 0.25.
map_tile_secs <- c(
  OpenStreetMap = 0.17,
  OpenStreetMap.DE = 0.48,
  OpenStreetMap.France = 0.70,
  OpenStreetMap.HOT = 0.29,
  OpenTopoMap = 0.31,
  Esri.WorldImagery = 0.13
)

#' Tile budget for a basemap and a time limit
#'
#' @param maptype String. Basemap name.
#' @param secs Numeric. Seconds allowed for fetching tiles.
#' @param cap Numeric. Most tiles allowed for any basemap. This limits memory:
#' `anlzMWRmap()` peaks at about 170 MB plus 5 MB per tile, so 48 tiles peak
#' near 410 MB. MassWateR versions that drew the basemap with tidyterra used
#' about 22 MB per tile and were killed on the 1.9 GB server at 81 tiles.
#'
#' @return Number of tiles to pass as `max_tiles` to `map_zoom()`.
#'
#' @noRd
map_max_tiles <- function(maptype, secs, cap = 48) {
  per_tile <- if (isTRUE(maptype %in% names(map_tile_secs))) {
    map_tile_secs[[maptype]]
  } else {
    0.25
  }
  max(min(floor(secs / per_tile), cap), 4)
}

# Highest zoom with useful tiles for each basemap in the Map tab, from
# leaflet-providers. Basemaps not listed use 18.
map_maxzoom <- c(
  Esri.WorldTerrain = 13,
  Esri.WorldShadedRelief = 13,
  Esri.OceanBasemap = 13,
  Esri.NatGeoWorldMap = 16,
  Esri.WorldGrayCanvas = 16,
  OpenTopoMap = 17
)

#' Basemap zoom for a map extent and output size
#'
#' @description `map_zoom()` picks the `zoom` passed to
#' [MassWateR::anlzMWRmap()] so the basemap tiles are about as sharp as the
#' plot they are drawn in, without downloading more than `max_tiles` tiles.
#' The extent matches `anlzMWRmap()`: the bounding box of the selected sites
#' plus a `buffdist` km buffer.
#'
#' @param sit Data frame of site metadata.
#' @param sites Character vector of selected site IDs.
#' @param px_w,px_h Numeric. Width and height of the plot in pixels.
#' @param maptype String. Basemap name.
#' @param buffdist Numeric. Buffer around the sites in km.
#' @param max_tiles Numeric. Most tiles to download.
#' @param panel_frac Numeric. Share of the plot taken by the map panel.
#'
#' @return Integer zoom, or 11 (the `anlzMWRmap()` default) when the extent or
#' plot size is unknown.
#'
#' @noRd
map_zoom <- function(sit, sites, px_w, px_h, maptype, buffdist = 2,
                     max_tiles = 64, panel_frac = 0.85) {
  default <- 11L
  if (is.null(sit) || length(sites) == 0 || !isTRUE(px_w > 0) ||
      !isTRUE(px_h > 0)) {
    return(default)
  }

  sel <- sit[sit$`Monitoring Location ID` %in% sites, , drop = FALSE]
  lon <- suppressWarnings(as.numeric(sel$`Monitoring Location Longitude`))
  lat <- suppressWarnings(as.numeric(sel$`Monitoring Location Latitude`))
  ok <- !is.na(lon) & !is.na(lat)
  if (!any(ok)) {
    return(default)
  }
  lon <- lon[ok]
  lat <- lat[ok]

  # buffer in degrees, close to anlzMWRmap()'s buffer in projected km
  dlat <- buffdist / 110.574
  dlon <- buffdist / (111.320 * cos(mean(range(lat)) * pi / 180))
  bbox <- c(
    xmin = min(lon) - dlon, xmax = max(lon) + dlon,
    ymin = max(min(lat) - dlat, -85), ymax = min(max(lat) + dlat, 85)
  )

  # zoom where 256 px tiles give at least the plot's pixels in each direction,
  # using Web Mercator y for the height
  merc <- function(y) log(tan(pi / 4 + y * pi / 360))
  z_w <- log2(px_w * panel_frac * 360 / (256 * (bbox[["xmax"]] - bbox[["xmin"]])))
  z_h <- log2(px_h * panel_frac * 2 * pi /
    (256 * (merc(bbox[["ymax"]]) - merc(bbox[["ymin"]]))))
  zmax <- if (isTRUE(maptype %in% names(map_maxzoom))) map_maxzoom[[maptype]] else 18
  z <- min(max(ceiling(max(z_w, z_h)), 5), zmax)

  # step down until the tiles covering the extent fit the budget, but never
  # below the old fixed zoom unless the extent needs less detail than that
  zfloor <- min(z, default)
  while (z > zfloor && map_tile_count(bbox, z) > max_tiles) {
    z <- z - 1
  }
  as.integer(z)
}

#' Number of slippy map tiles covering a lon/lat bounding box at a zoom
#'
#' @param bbox Named numeric with xmin, xmax, ymin, ymax in degrees.
#' @param z Integer zoom.
#'
#' @noRd
map_tile_count <- function(bbox, z) {
  n <- 2^z
  tile_x <- function(lon) floor((lon + 180) / 360 * n)
  tile_y <- function(lat) {
    r <- lat * pi / 180
    floor((1 - log(tan(r) + 1 / cos(r)) / pi) / 2 * n)
  }
  nx <- tile_x(bbox[["xmax"]]) - tile_x(bbox[["xmin"]]) + 1
  ny <- tile_y(bbox[["ymin"]]) - tile_y(bbox[["ymax"]]) + 1
  nx * ny
}

#' Check if the map needs the NHD API for water features
#'
#' @description `map_useapi()` returns `TRUE` if any selected site is outside
#' the area covered by the MassWateRdata water feature layers that
#' [MassWateR::anlzMWRmap()] uses by default. Those sites need
#' `useapi = TRUE` to show water features. The covered area is an approximate
#' outline built by `data-raw/nhd_coverage.R`, which includes Massachusetts,
#' the Connecticut and Merrimack River watersheds in Vermont and New
#' Hampshire, and parts of CT, RI, and NY. Sites near the coast and on islands
#' in Massachusetts are inside.
#'
#' @param sit Data frame of site metadata.
#' @param sites Character vector of selected site IDs.
#' @param coverage `sfc` polygon of the covered area in EPSG 26986.
#'
#' @return `TRUE` if any selected site with coordinates is outside the
#' covered area, otherwise `FALSE`.
#'
#' @noRd
map_useapi <- function(sit, sites, coverage = nhd_coverage) {
  if (is.null(sit) || length(sites) == 0) {
    return(FALSE)
  }

  sel <- sit[sit$`Monitoring Location ID` %in% sites, , drop = FALSE]
  lon <- suppressWarnings(as.numeric(sel$`Monitoring Location Longitude`))
  lat <- suppressWarnings(as.numeric(sel$`Monitoring Location Latitude`))
  ok <- is.finite(lon) & is.finite(lat)
  if (!any(ok)) {
    return(FALSE)
  }

  pts <- sf::st_sfc(
    lapply(which(ok), function(i) sf::st_point(c(lon[i], lat[i]))),
    crs = 4326
  )
  pts <- sf::st_transform(pts, sf::st_crs(coverage))
  any(lengths(sf::st_intersects(pts, coverage)) == 0)
}

#' Map results, without water features if the NHD API fails
#'
#' @description `map_with_water()` calls [MassWateR::anlzMWRmap()], using the
#' NHD API for water features when `useapi` is `TRUE`. The API can be slow or
#' unavailable, so if that call fails the map is made again without water
#' features and a notification explains why. A failure that also happens
#' without water features is not caused by the API and is passed on.
#'
#' @param ... Arguments passed on to [MassWateR::anlzMWRmap()].
#' @param addwater String for the water feature detail, or `NULL` for none.
#' @param useapi Logical. Get water features from the NHD API.
#' @param session Shiny session for the notification, or `NULL` for none.
#' @param mapfun Function that makes the map, for testing.
#'
#' @return A ggplot object.
#'
#' @noRd
map_with_water <- function(..., addwater = NULL, useapi = FALSE,
                           session = shiny::getDefaultReactiveDomain(),
                           mapfun = anlzMWRmap) {
  if (is.null(addwater) || !isTRUE(useapi)) {
    return(mapfun(..., addwater = addwater, useapi = FALSE))
  }

  tryCatch(
    mapfun(..., addwater = addwater, useapi = TRUE),
    error = function(e) {
      if (inherits(e, "shiny.silent.error") || inherits(e, "validation")) {
        stop(e)
      }
      p <- mapfun(..., addwater = NULL, useapi = FALSE)
      if (!is.null(session)) {
        shiny::showNotification(
          paste(
            "Water features for these sites come from the USGS National",
            "Hydrography Dataset service, which did not respond. The map is",
            "shown without water features. Try again later."
          ),
          type = "warning",
          duration = 15,
          session = session
        )
      }
      p
    }
  )
}
