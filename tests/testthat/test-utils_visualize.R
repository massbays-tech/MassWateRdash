test_that("parse_custom_thresh() parses semicolon entries", {
  out <- parse_custom_thresh("5; 8.5", " Low ;High")
  expect_null(out$error)
  expect_equal(out$thresh$thresh, c(5, 8.5))
  expect_equal(out$thresh$label, c("Low", "High"))

  # trailing semicolon is ignored
  out <- parse_custom_thresh("5;", "Low;")
  expect_null(out$error)
  expect_equal(nrow(out$thresh), 1)
})

test_that("parse_custom_thresh() returns NULL for blank entries", {
  out <- parse_custom_thresh("", "  ")
  expect_null(out$error)
  expect_null(out$thresh)

  out <- parse_custom_thresh(NULL, NULL)
  expect_null(out$error)
  expect_null(out$thresh)
})

test_that("parse_custom_thresh() catches invalid entries", {
  expect_match(parse_custom_thresh("5; 8", "Low")$error, "2 value\\(s\\) and 1 label")
  expect_match(parse_custom_thresh("5", "")$error, "1 value\\(s\\) and 0 label")
  expect_match(parse_custom_thresh("5; abc", "Low; High")$error, "abc")
  expect_match(parse_custom_thresh("5;; 8", "a; b; c")$error, "empty")
  expect_match(parse_custom_thresh("5; 8", "Low; Low")$error, "unique")
  expect_null(parse_custom_thresh("5; abc", "Low")$thresh)
})

test_that("add_custom_thresh() styles lines and keeps data on top", {
  p <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) +
    ggplot2::geom_point()

  expect_identical(add_custom_thresh(p, NULL), p)

  thresh <- data.frame(thresh = 1:5, label = letters[1:5])
  out <- add_custom_thresh(p, thresh)
  expect_s3_class(out$layers[[1]]$geom, "GeomHline")
  expect_s3_class(out$layers[[2]]$geom, "GeomPoint")

  lyr <- ggplot2::layer_data(out, 1)
  expect_equal(lyr$linetype, c("dashed", "dotted", "dashed", "dotted", "dashed"))
  expect_equal(lyr$colour, c("tan", "tan", "#0072B2", "#0072B2", "#D55E00"))
})

test_that("map_zoom matches basemap detail to the map extent and plot size", {
  sit <- data.frame(
    `Monitoring Location ID` = c("a", "b", "c", "d"),
    `Monitoring Location Latitude` = c(42.40, 42.405, 42.40, 42.80),
    `Monitoring Location Longitude` = c(-71.40, -71.405, -71.90, -71.40),
    check.names = FALSE
  )

  # a small cluster of sites gets more detail than sites spread ~50 km apart
  small <- map_zoom(sit, c("a", "b"), 1500, 900, "Esri.WorldImagery")
  wide <- map_zoom(sit, c("a", "c", "d"), 1500, 900, "Esri.WorldImagery")
  expect_gt(small, wide)
  expect_gt(small, 11L)

  # a larger plot never gets less detail
  expect_gte(
    map_zoom(sit, c("a", "b"), 3000, 1800, "Esri.WorldImagery", max_tiles = 1e4),
    map_zoom(sit, c("a", "b"), 1500, 900, "Esri.WorldImagery", max_tiles = 1e4)
  )

  # capped at the basemap's highest zoom
  expect_lte(
    map_zoom(sit, "a", 6000, 6000, "Esri.WorldShadedRelief", max_tiles = 1e4),
    13L
  )

  # the tiles at the chosen zoom fit the budget
  z <- map_zoom(sit, c("a", "c", "d"), 9000, 5400, "OpenStreetMap", max_tiles = 36)
  dlat <- 2 / 110.574
  dlon <- 2 / (111.320 * cos(42.6 * pi / 180))
  bbox <- c(xmin = -71.90 - dlon, xmax = -71.40 + dlon,
            ymin = 42.40 - dlat, ymax = 42.80 + dlat)
  expect_lte(map_tile_count(bbox, z), 36)
  expect_gt(map_tile_count(bbox, z + 1), 36)

  # a tight budget never drops below the old fixed zoom of 11
  expect_identical(
    map_zoom(sit, c("a", "c", "d"), 9000, 5400, "OpenStreetMap", max_tiles = 4),
    11L
  )

  # unknown extent or plot size falls back to the anlzMWRmap() default
  expect_identical(map_zoom(sit, character(0), 1500, 900, "OpenStreetMap"), 11L)
  expect_identical(map_zoom(NULL, "a", 1500, 900, "OpenStreetMap"), 11L)
  expect_identical(map_zoom(sit, "a", NULL, NULL, "OpenStreetMap"), 11L)
  expect_identical(map_zoom(sit, "zzz", 1500, 900, "OpenStreetMap"), 11L)
})

test_that("map_max_tiles gives slow basemaps fewer tiles", {
  expect_lt(
    map_max_tiles("OpenStreetMap.DE", secs = 5),
    map_max_tiles("Esri.WorldImagery", secs = 5, cap = 100)
  )
  # the memory cap holds however much time is allowed
  expect_identical(map_max_tiles("Esri.WorldImagery", secs = 1000), 48)
  expect_gte(map_max_tiles("OpenStreetMap.France", secs = 0), 4)
  expect_identical(map_max_tiles("unknown", secs = 10, cap = 100), 40)
})

test_that("map_useapi uses the NHD API only for sites outside the MassWateRdata area", {
  sit <- rbind(
    tst$sitdat[, 1:4],
    data.frame(
      "Monitoring Location ID" = c("PTOWN", "NANT", "CONCNH", "PORTME", "BURLVT", "NOXY"),
      "Monitoring Location Name" = c("Provincetown harbor", "Nantucket", "Concord NH", "Portland ME", "Burlington VT", "No coordinates"),
      "Monitoring Location Latitude" = c(42.048, 41.284, 43.21, 43.66, 44.48, NA),
      "Monitoring Location Longitude" = c(-70.186, -70.099, -71.54, -70.26, -73.21, NA),
      check.names = FALSE
    )
  )

  # example sites, coastal and island sites in Massachusetts, and the
  # Merrimack watershed in New Hampshire use the MassWateRdata layers
  expect_false(map_useapi(sit, tst$sitdat$`Monitoring Location ID`))
  expect_false(map_useapi(sit, c("PTOWN", "NANT", "CONCNH")))

  # any site outside the area needs the API
  expect_true(map_useapi(sit, "PORTME"))
  expect_true(map_useapi(sit, "BURLVT"))
  expect_true(map_useapi(sit, c("ABT-026", "PORTME")))

  # nothing to check
  expect_false(map_useapi(NULL, "ABT-026"))
  expect_false(map_useapi(sit, character(0)))
  expect_false(map_useapi(sit, "NOXY"))
})

test_that("map_with_water passes useapi only when water features are shown", {
  calls <- list()
  mapfun <- function(...) {
    calls[[length(calls) + 1]] <<- list(...)
    "map"
  }

  expect_identical(map_with_water(param = "DO", addwater = "medium", useapi = FALSE, mapfun = mapfun), "map")
  expect_identical(map_with_water(param = "DO", addwater = NULL, useapi = TRUE, mapfun = mapfun), "map")
  expect_identical(map_with_water(param = "DO", addwater = "low", useapi = TRUE, mapfun = mapfun), "map")

  expect_identical(sapply(calls, `[[`, "useapi"), c(FALSE, FALSE, TRUE))
  expect_identical(calls[[1]]$addwater, "medium")
  expect_null(calls[[2]]$addwater)
  expect_identical(calls[[3]]$param, "DO")
})

test_that("map_with_water draws the map without water features if the NHD API fails", {
  calls <- list()
  mapfun <- function(...) {
    args <- list(...)
    calls[[length(calls) + 1]] <<- args
    if (isTRUE(args$useapi)) {
      stop("\tRequest for NHD streams/flowlines failed: Timeout was reached")
    }
    "map without water"
  }

  # notification sent to the session
  sent <- NULL
  session <- list(sendNotification = function(type, message) sent <<- message)

  result <- map_with_water(param = "DO", addwater = "medium", useapi = TRUE, session = session, mapfun = mapfun)
  expect_identical(result, "map without water")
  expect_length(calls, 2)
  expect_null(calls[[2]]$addwater)
  expect_false(calls[[2]]$useapi)
  expect_match(sent$html, "did not respond")
  expect_identical(sent$type, "warning")

  # no session, no notification
  expect_identical(map_with_water(param = "DO", addwater = "medium", useapi = TRUE, session = NULL, mapfun = mapfun), "map without water")
})

test_that("map_with_water passes on errors that are not caused by the NHD API", {
  mapfun <- function(...) stop("No data for DO")
  expect_error(
    map_with_water(param = "DO", addwater = "medium", useapi = TRUE, session = NULL, mapfun = mapfun),
    "No data for DO"
  )
})
