library(terra)
library(here)


#dateipfade relativ

gadm_file <- here("input","Geo", "gadm41_AFG_2.shp")
gadm_vector <- vect(gadm_file)

#gadm_vector zum anschauen
#length(gadm_vector)

#viirs file erstmal für ein jahr
#TODO später: durch loop für alle jahre ersetzen

viirs_file <- here("input", "VNL annual", "VNL_npp_2024_global_vcmslcfg_v2_c202502261200.average_masked.dat.tif")

viirs_raster <- rast(viirs_file)

print(crs(gadm_vector))  # zeigt Projektion des Vektors
print(crs(viirs_raster))  # zeigt Projektion des Rasters

#Beide haben EPSG:4326 und das Koordinatensystem ist WGS 84.

#extract: SUMME der Rasterwerte für jeden Distrikt [Lessmann hat Summe vorgeschlagen, das habe ich deswegen angepasst]
#extract(raster, vector, fun = ..., na.rm = ...), 
#fun ist funktion 
#na.rm ist remove missing values

extracted_data <- extract(viirs_raster, gadm_vector, fun = sum, na.rm = TRUE)
  
NTL_24 <- cbind(gadm_vector, extracted_data)  # optional: Geometrie behalten
NTL_24_frame <- as.data.frame(NTL_24)  # Konvertiere in reinen DataFrame

#colnames(NTL_24_frame)
colnames(NTL_24_frame)[colnames(NTL_24_frame) == "VNL_npp_2024_global_vcmslcfg_v2_c202502261200.average_masked.dat"] <- "NTL_2024_avg_masked_mean"

View(NTL_24_frame)
