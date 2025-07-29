install.packages("modisfast")
install.packages("mapview")
library(modisfast)
library(sf)
library(terra)
library(mapview)

collections <- mf_list_collections()
print(str(collections))

# Suche nach VIIRS oder "Nighttime"
nightlight_collections <- collections[grepl("VIIRS|Night|Nighttime", collections$long_name, ignore.case = TRUE), ]

print(nightlight_collections[, c("collection", "long_name", "source", "nature")])

print(nightlight_collections[, c("collection", "long_name", "source","url_metadata", "nature", "start_date", "end_date", "spatial_coverage")])