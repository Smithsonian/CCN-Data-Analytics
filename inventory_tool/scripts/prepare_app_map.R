# Prepare Territory Shapefiles for App Input

library(plyr)
library(dplyr)
library(readr)
library(tidyr)
library(sf)
library(leaflet)
library(rmapshaper)
library(geojsonsf)

#read in shp files for data analytics based map
world_ccn <- st_read("data/CCN_maps/CCN_Countries_and_EEZ_map.shp") %>% 
  filter(source != "EEZ")

# sort(unique(world_ccn$territory))

terrs <- sort(unique(world_ccn$territory))
selected_geo <- terrs[sample(1:length(terrs), 1)]
selected_geo <- c("Belize", "Guatemala", "El Salvador", "Honduras", 
                  "Nicaragua", "Costa Rica", "Panama")
# investigate preservation of small island nations
# selected_geo <- c("Marshall Islands")
# "Clipperton", "Marshall Islands", "Tuvalu") get dropped with default ms_simplify settings

orig_geo <- world_ccn %>% filter(territory %in% selected_geo)

## SF 
st_geo <- world_ccn %>% 
  filter(territory %in% selected_geo) %>%
  st_make_valid() %>%
  # https://www.r-bloggers.com/2021/03/simplifying-geospatial-features-in-r-with-sf-and-rmapshaper/
  # simplify features with a dTolerance of 1000 = 1km
  st_simplify(., preserveTopology = T, dTolerance = 1000) %>%
  # drop empty geometries before plotting
  filter(!st_is_empty(.))

# RMapShaper
ms_geo <- world_ccn %>% 
  filter(territory %in% selected_geo) %>% 
  # st_make_valid() %>%
  # st_buffer(dist = 1000, nQuadSegs = 1) %>% 
  rmapshaper::ms_simplify(keep_shapes = T, 
                          # weighting = 0.5,
                          keep = 0.01, # default 0.05
                          # no_repair = F,
                          explode = F) 
# system.time()

# see about plotting from coordinates ...not yet 


## GeoJSON
# library(geojsonsf)
## Convert from sf to GeoJSON
json_geo <- sf_geojson(ms_geo, atomise = F)
# https://rstudio.github.io/leaflet/articles/json.html

json_subset <- subset(json_geo, territory %in% c("Belize"))

bounds <- st_bbox(ms_geo %>% filter(territory == "Belize")) %>% as.vector()

# plot in leaflet
leaflet() %>% 
  addTiles() %>% 
  addGeoJSON(json_subset, weight = 1) %>% 
  flyToBounds(bounds[1], bounds[2], bounds[3], bounds[4])

## Plot All Maps ####

# map the difference
leaflet() %>% 
  # basemap options
  # addTiles(group = "OSM (default)") %>%
  addProviderTiles(providers$CartoDB, group = "CartoDB") %>% 
  
  # add polygon layers to compare simplifications visually
  # addPolygons(data = orig_geo, weight = 2,
  #             group = "original") %>% 
  addPolygons(data = st_geo, weight = 2,
              group = "st_simplify", color = "blue") %>% 
  addPolygons(data = ms_geo, weight = 2,
              group = "ms_simplify", color = "red") %>% 
  addGeoJSON(json_geo, weight = 1,
             group = "geo_json", color = "green") %>% 
  #add layer options 
  addLayersControl(
    # baseGroups = c("OSM (default)", "CartoDB"),
    overlayGroups = c("st_simplify", "ms_simplify", "geo_json"),
    options = layersControlOptions(collapsed = FALSE)
  )

## Create Simplified version of the territory shapefile

territories_simplified <- world_ccn %>% 
  ms_simplify(keep_shapes = T, keep = 0.01) # 1.9MB
  # st_make_valid() %>% 
  # st_simplify(., preserveTopology = T, dTolerance = 500) %>% 
  # # drop empty geometries before plotting
  # filter(!st_is_empty(.))
# https://tmap.geocompx.org/xx-data_processing
# st_coverageSimplify?

# this simplification drops two territories
# which(!(unique(world_ccn$territory) %in% unique(territories_simplified$territory)))
unique(world_ccn$territory)[which(!(unique(world_ccn$territory) %in% unique(territories_simplified$territory)))] # Clipperton
# unique(world_ccn$territory)[120] # Monaco (restored with dTolerance 500)

# write the shapefiles to the app input folder
st_write(territories_simplified, "inventory_tool/app_input/territory_shapefiles/ccn_territory_map.shp", append = F)

