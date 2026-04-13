library(sf)
library(dplyr)

# get data file https://data-nifc.opendata.arcgis.com/datasets/nifc::wfigs-interagency-fire-perimeters/about

# 1. Load the heavy file
fires <- st_read("./data/WFIGS_Interagency_Perimeters_-6137106134146866405.gpkg")

# 2. Extract the Fire Year for color-coding
fires <- fires %>%
  mutate(FireYear = as.numeric(format(as.Date(attr_FireDiscoveryDateTime), "%Y")))

# 3. Transform to a projected coordinate system (Web Mercator / EPSG:3857)
# We do this because native simplification needs to be calculated in METERS, not degrees.
fires_proj <- st_transform(fires, crs = 3857)

# 4. Simplify using native GEOS (Fast and low-memory)
# dTolerance is the simplification threshold in meters. 
# 250 meters removes excess vertices while keeping the perimeter highly recognizable.
fires_simple <- st_simplify(fires_proj, preserveTopology = TRUE, dTolerance = 250)

# 5. Transform back to WGS84 (EPSG:4326) so Leaflet can read it properly
fires_final <- st_transform(fires_simple, crs = 4326)

# 6. Save the new, lightweight file
st_write(fires_final, "./data/WFIGS_simplified.gpkg", append = FALSE)