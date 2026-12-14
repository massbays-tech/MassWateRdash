# Approximate area covered by the MassWateRdata water feature layers, used by
# map_useapi() to decide if anlzMWRmap() needs the NHD API (useapi = TRUE) for
# water features. The layers cover Massachusetts, the Vermont part of the
# Connecticut River watershed, the New Hampshire part of the Merrimack River
# watershed, and parts of CT, RI, and NY.
#
# The outline is every 1 km cell with a feature (other than area polygons over
# 50 km2), grown by 3 km so coastal and island sites near features are inside,
# with holes filled and simplified to about 500 m. Rerun if the MassWateRdata layers change, then rerun
# internal_variables.R to save it with the other internal data.

library(sf)

lyrs <- c("streamsMWR", "riversMWR", "pondsMWR")
geoms <- lapply(lyrs, function(lyr) {
  url <- paste0("https://github.com/massbays-tech/MassWateRdata/raw/main/data/", lyr, ".RData")
  x <- MassWateR::utilMWRhttpgrace(url)
  if (is.null(x)) stop("Could not download ", lyr)
  g <- st_geometry(st_transform(x, 26986))
  # leave out large area polygons, such as the ocean and bays in the rivers layer,
  # whose shorelines reach far past the land that has features
  big <- grepl("POLYGON", st_geometry_type(g)) & as.numeric(st_area(g)) > 50e6
  g[!big]
})

# 1 km cells with any feature vertex
vertices <- function(g) {
  typ <- as.character(st_geometry_type(g))
  do.call(rbind, lapply(unique(typ), function(t) st_coordinates(g[typ == t])[, 1:2]))
}
xy <- do.call(rbind, lapply(geoms, vertices))
cells <- unique(floor(xy / 1000))
pts <- st_as_sf(as.data.frame((cells + 0.5) * 1000), coords = c("X", "Y"), crs = 26986)

# grow, merge, fill holes, simplify
cov <- st_union(st_buffer(pts, 3000 + 500 * sqrt(2), nQuadSegs = 2))
cov <- st_cast(cov, "POLYGON")
cov <- st_sfc(lapply(cov, function(p) st_polygon(list(p[[1]]))), crs = 26986)
cov <- st_union(cov)
cov <- st_simplify(cov, preserveTopology = TRUE, dTolerance = 500)

# kept in EPSG 26986 so the point test in map_useapi() is planar
nhd_coverage <- cov

saveRDS(nhd_coverage, "data-raw/nhd_coverage.rds")
