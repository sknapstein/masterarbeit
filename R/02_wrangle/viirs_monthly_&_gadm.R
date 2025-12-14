library(terra)
library(sf)
library(dplyr)
library(purrr)
library(stringr)
library(here)
library(tidyr)


# Pfad zur monatlichen Datenbasis
# das hier drunter geht nur auf dem uni pc! 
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
  df_extracted <- extract(light_masked, gadm_vector, fun = sum,
                          #### HIER IST DER FEHLER fun = sum ######
                          na.rm = TRUE) %>%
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


### ICH HABE VIELE NA UND NAN IN DEM DATENSATZ ENTDECKT
## DER SACHE MÖCHTE ICH AUF DEN GRUND GEHEN

sf_ntl_monthly_updated <- readRDS(here("output", "cache", "sf_ntl_monthly_updated.rds"))

df_ntl_month <- sf_ntl_monthly_updated %>% 
  st_drop_geometry() %>%
  select(starts_with("NTL_"))

# Anzahl NA pro Spalte
na_counts <- colSums(is.na(df_ntl_month))

# Anzahl NaN pro Spalte
nan_counts <- colSums(is.nan(as.matrix(df_ntl_month)))

# Ergebnis kombinieren
NA_summary <- data.frame(
  Variable = names(df_ntl_month),
  NA_count = na_counts,
  NaN_count = nan_counts
)

NA_summary <- NA_summary %>%
  filter(NA_count > 1 | NaN_count > 1)


# Monat aus Variable extrahieren (z. B. "NTL_202006_sum_masked" → "06")
NA_summary <- NA_summary %>%
  mutate(
    Monat = substr(Variable, 9, 10)  # Zeichen 9–10 = Monat
  )

library(writexl)
write_xlsx(NA_summary, here("output", "NTL_NA_summary.xlsx"))


# Gruppieren nach Monat, aggregieren der Summen
NA_summary_monthly <- NA_summary %>%
  group_by(Monat) %>%
  summarise(
    total_NA = sum(NA_count, na.rm = TRUE),
    total_NaN = sum(NaN_count, na.rm = TRUE)
  ) %>%
  arrange(Monat)

# als latex tabelle speichern

library(knitr)
library(kableExtra)

# Als LaTeX speichern
kable(
  NA_summary_monthly,
  format = "latex",
  booktabs = TRUE,
  caption = "Monthly NA and NaN Counts"
) %>%
  kable_styling(latex_options = c("hold_position")) %>%
  save_kable(
    here("output", "plots", "NA_summary_monthly.tex")
  )


# Liste problematischer Spalten
problem_months <- NA_summary$Variable

# Nur die betroffenen Spalten + ID
ntl_problem_subset <- sf_ntl_monthly_updated %>%
  st_drop_geometry() %>%
  select(ID, NAME_1, NAME_2, all_of(problem_months))

ntl_problem_subset <- ntl_problem_subset %>%
  mutate(
    NA_count = rowSums(is.na(.)),
    NaN_count = rowSums(sapply(., function(x) is.nan(as.numeric(x))))
  ) %>%
  select(ID, NAME_1, NAME_2, NA_count, NaN_count)


# Mergen mit Geometrien
sf_district_missing <- sf_ntl_monthly_updated %>%
  select(ID, geometry) %>%
  left_join(ntl_problem_subset, by = "ID")


library(ggplot2)

ggplot(sf_district_missing) +
  geom_sf(aes(fill = NA_count)) +
  scale_fill_viridis_c(option = "inferno", na.value = "lightgrey") +
  labs(fill = "Number of \nmissing months") +
  ggspatial::annotation_scale( pad_x = unit(9, "cm"),
                               pad_y = unit(0, "cm")) +
  theme_minimal()

ggsave(
  filename = here::here("output", "plots", "na_count_districts.png"),
  width = 8,
  height = 6,
  dpi = 300
)


##### OKAY, neuer Plan: Die Monate in Quartale einteilen

# Datensatz kopieren
sf_ntl_quarterly <- sf_ntl_monthly_updated %>%
  # ins lange Format: jede Zeile = ein Distrikt-Monat
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = "date_var",
    values_to = "ntl_value"
  ) %>%
  # Jahr und Monat extrahieren
  mutate(
    year = str_sub(date_var, 5, 8),
    month = str_sub(date_var, 9, 10),
    year = as.integer(year),
    month = as.integer(month),
    quarter = case_when(
      month %in% 1:3 ~ 1,
      month %in% 4:6 ~ 2,
      month %in% 7:9 ~ 3,
      month %in% 10:12 ~ 4
    ),
    quarter_label = paste0(year, "Q", quarter)
  ) %>%
  # Quartalsdurchschnitt berechnen (NAs werden automatisch ignoriert mit na.rm = TRUE)
  group_by(across(c(GID_0:geometry)), quarter_label) %>%
  summarise(ntl_value = mean(ntl_value, na.rm = TRUE), .groups = "drop") %>%
  # ins breite Format zurück
  pivot_wider(
    names_from = quarter_label,
    values_from = ntl_value,
    names_prefix = "NTL_",
    names_sep = "_"
  )

saveRDS(sf_ntl_quarterly, here("output", "cache", "sf_ntl_quarterly.rds"))


