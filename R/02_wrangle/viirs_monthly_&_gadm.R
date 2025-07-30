library(terra)
library(sf)
library(dplyr)
library(purrr)
library(stringr)
library(here)

# Pfad zur monatlichen Datenbasis
viirs_monthly_dir <- "Z:/VIIRS_monthly_nightlights/monthly/75N060E"


# GADM-Vektor vorbereiten
gadm_vector <- vect(here("input", "Geo", "gadm41_AFG_2.shp"))
gadm_vector$ID <- 1:nrow(gadm_vector)

# Zielmonate für Test
all_months <- format(seq.Date(as.Date("2018-01-01"), as.Date("2024-12-01"), by = "month"), "%Y%m")

# Liste für Ergebnisse
list_df_monthly <- list()

for (month in all_months) {
  
  # Datei-Muster: SVDNB_npp_YYYYMMDD-YYYYMMDD...rade9h / cf_cvg
  pattern_rade9h <- paste0("SVDNB_npp_", month, ".*rade9h.tif$")
  pattern_cf_cvg <- paste0("SVDNB_npp_", month, ".*cf_cvg.tif$")
  
  file_rade9h <- list.files(viirs_monthly_dir, pattern = pattern_rade9h, full.names = TRUE)
  file_cf_cvg <- list.files(viirs_monthly_dir, pattern = pattern_cf_cvg, full.names = TRUE)
  
  if (length(file_rade9h) == 0 | length(file_cf_cvg) == 0) {
    warning("Fehlende Dateien für Monat: ", month)
    next
  }
  
  # Lade Raster
  light_rade9h <- rast(file_rade9h[1])
  cf_cvg <- rast(file_cf_cvg[1])
  
  # Maskiere Lichtdaten dort, wo keine wolkenfreie Beobachtung
  light_masked <- mask(light_rade9h, cf_cvg, maskvalues = 0)
  
  # Anzahl NA in masked raster berechnen
  n_na <- global(is.na(light_masked), "sum", na.rm = FALSE)[[1]]
  
  # Ausgabe in die Konsole
  cat(">> Monat:", month, "| Anzahl NA nach Maskierung:", n_na, "\n")
  
  # Extrahiere Summenwerte pro Distrikt
  df_extracted <- extract(light_masked, gadm_vector, fun = sum, na.rm = TRUE) %>%
    as.data.frame()
  
  # Spalte umbenennen
  colnames(df_extracted)[2] <- paste0("NTL_", month, "_sum_masked")
  
  # Nur ID und neue Spalte behalten
  df_extracted <- df_extracted %>% select(ID, matches("NTL_"))
  
  # In Liste speichern
  list_df_monthly[[month]] <- df_extracted
  
  cat("Verarbeite Monat:", month, "(", which(all_months == month), "von", length(all_months), ")\n")
}

# Monatsdaten zusammenführen
df_ntl_monthly <- reduce(list_df_monthly, full_join, by = "ID")

# Als sf zusammenführen
sf_gadm <- st_as_sf(gadm_vector)
sf_ntl_monthly_final <- sf_gadm %>% left_join(df_ntl_monthly, by = "ID")

###### NAchtrag weil drei Monate nicht funktioniert haben
#### 202203 und 202204 waren noch nicht vollständig entpackt
#### 202208 hat einen etwas anderen Dateinamen; Die Sensorkennung ist j01 statt npp 

#### Deswegen neuer Code zum nachladend der fehlenden drei Monate


# Nur fehlende Monate
missing_months <- c("202203", "202204", "202208")
list_df_missing <- list()

for (month in missing_months) {
  
  pattern_rade9h <- paste0("SVDNB_.*_", month, ".*avg_rade9h.tif$")
  pattern_cf_cvg <- paste0("SVDNB_.*_", month, ".*cf_cvg.tif$")
  
  file_rade9h <- list.files(viirs_monthly_dir, pattern = pattern_rade9h, full.names = TRUE)
  file_cf_cvg <- list.files(viirs_monthly_dir, pattern = pattern_cf_cvg, full.names = TRUE)
  
  if (length(file_rade9h) == 0 | length(file_cf_cvg) == 0) {
    warning("Fehlende Dateien für Monat: ", month)
    next
  }
  
  light_rade9h <- rast(file_rade9h[1])
  cf_cvg <- rast(file_cf_cvg[1])
  
  light_masked <- mask(light_rade9h, cf_cvg, maskvalues = 0)
  
  n_na <- global(is.na(light_masked), "sum", na.rm = FALSE)[[1]]
  cat(">> Monat:", month, "| NA-Pixel:", n_na, "\n")
  
  df_extracted <- extract(light_masked, gadm_vector, fun = sum, na.rm = TRUE) %>%
    as.data.frame()
  
  colnames(df_extracted)[2] <- paste0("NTL_", month, "_sum_masked")
  df_extracted <- df_extracted %>% select(ID, matches("NTL_"))
  
  list_df_missing[[month]] <- df_extracted
}


# Monatswerte als DataFrame kombinieren
df_missing <- reduce(list_df_missing, full_join, by = "ID")

# sf extrahieren
sf_ntl_all <- st_as_sf(sf_ntl_monthly_final)

# Nur IDs + fehlende Werte kombinieren
sf_ntl_monthly <- sf_ntl_all %>%
  left_join(df_missing, by = "ID")

View(sf_ntl_monthly)

# Speichern
saveRDS(sf_ntl_monthly, here("output", "cache", "sf_ntl_monthly_updated.rds"))

