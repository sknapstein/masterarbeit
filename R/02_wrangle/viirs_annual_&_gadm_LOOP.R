library(terra)
library(dplyr)
library(purrr)
library(here)

####

# ACHTUNG #

# DAS GANZE SKRIPT AUSZUFÜHREN DAUERT WEGEN DES LOOPS EIN PAAR MINUTEN
# BAU EINFACH DIESEN CODE EIN UM DAS ERGEBNIS DIREKT ZU LESEN
# sf_ntl_annu_final <- readRDS(here("output", "cache", sf_ntl_annu_final.rds"))

####


# GADM-Vektor und DataFrame
gadm_vector <- vect(here("input", "Geo", "gadm41_AFG_2.shp"))
df_gadm <- as.data.frame(gadm_vector)
df_gadm$ID <- 1:nrow(df_gadm)  # falls nicht vorhanden

# Jahre und Input-Verzeichnis
years <- 2018:2024
viirs_dir <- here("input", "VNL annual")

# Liste für extrahierte Jahresdaten
list_df_extracted <- list()

for (year in years) {
  file_pattern <- paste0("VNL_npp_", year, "_global")
  viirs_file <- list.files(viirs_dir, pattern = file_pattern, full.names = TRUE)
  
  if (length(viirs_file) == 0) {
    warning("Keine Datei für Jahr ", year, " gefunden.")
    next
  }
  
  message("Verwende Datei für ", year, ": ", viirs_file[1])
  viirs_raster <- rast(viirs_file[1])
  
  # Extrahiere Rasterwerte pro Distrikt
  df_extracted <- extract(viirs_raster, gadm_vector, fun = sum, na.rm = TRUE) %>% ##WICHTIG HIER Summe (fun=sum) nutzen, das hat Leßmann vorgeschlagen
    as.data.frame()
  
  # Ursprünglichen Spaltennamen herausfinden
  original_col <- names(df_extracted)[2]
  
  # Neuen Namen für die NTL-Spalte
  new_col <- paste0("NTL_", year, "_avg_masked_mean")
  
  # Umbenennen
  colnames(df_extracted)[2] <- new_col
  
  # Reduziere auf ID + neue Spalte
  df_extracted <- df_extracted %>% select(ID, all_of(new_col))
  
  # Speichern
  list_df_extracted[[as.character(year)]] <- df_extracted
}

# Verbinde alle Jahre über die ID-Spalte
df_ntl_annu <- reduce(list_df_extracted, full_join, by = "ID")

# Merge mit GADM-Daten
# terra → sf (direkt nach Schleife, sobald df_ntl_annu fertig ist)
gadm_vector$ID <- 1:nrow(gadm_vector)
sf_gadm <- st_as_sf(gadm_vector)

# Geodaten und Lichtdaten zusammenführen → direkt als sf speichern
sf_ntl_annu_final <- sf_gadm %>%
  left_join(df_ntl_annu, by = "ID")

# Anzeige
View(sf_ntl_annu_final)

# Speichern
saveRDS(sf_ntl_annu_final, here("output", "cache", "sf_ntl_annu_final.rds"))
