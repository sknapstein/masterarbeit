# jetzt will ich alle distrikte anhand der koordinaten den passenden distrikten im GADM file zuordnen
# dazu sollen die koordinaten zu punkten gemacht werden
# dann soll überprüft werden in welchen vektor von GADM_2 diese punkte fallen,
# natürlich nur wenn vorhanden (lat, lon)
# dieser NAME_2 soll dann in die spalte mapped_district.y eingetragen werden


library(sf)          # für räumliche Daten
library(dplyr)       # für Datenmanipulation
library(readr)       # zum Einlesen
library(here)        # für Pfade
library(ggplot2)

gadm_1 <- st_read(here("input", "Geo", "gadm41_AFG_1.shp"))
gadm_2 <- st_read(here("input", "Geo", "gadm41_AFG_2.shp"))  # Pfad ggf. anpassen

# Datensatz mit lat/lon (z. B. die aus Koordinaten berechnete CSV)
df_coords <- read_csv2(here("output", "district_mapping_with_coords_4.csv"))

# Filter auf Zeilen mit gültigen Koordinaten
df_points <- df_coords %>%
  filter(!is.na(lat), !is.na(lon), is.na(mapped_district.y)) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326)


# 4. Spatial Join (punkt in polygon)
points_matched <- st_join(df_points, gadm_2["NAME_2"])

# 5. NAME_2 zurück in df$mapped_district.y schreiben
df_coords$mapped_district.y[match(points_matched$District, df_coords$District)] <- points_matched$NAME_2

df_coords %>% filter(!is.na(lat), is.na(mapped_district.y)) %>%
  select(District, Province, lat, lon, Coordinates_clean)
# sollte jetzt leer sein

##ICH MUSS AUCH NOCH DIE PROVINZEN GEOMATCHEN

# Spatial Join: Distriktpunkte in Provinzgrenzen (gadm_1)
points_matched_prov <- st_join(df_points, gadm_1["NAME_1"])

# NAME_1 aus gadm_1 in mapped_province.y übernehmen
df_coords$mapped_province.y[match(points_matched_prov$District, df_coords$District)] <- points_matched_prov$NAME_1

#händisch zurmat zu Shamul zuordnen 
df_coords <- df_coords %>%
  mutate(mapped_district.y = case_when(
    District == "Shamul *" & Province == "Paktya" ~ "Zurmat",
    TRUE ~ mapped_district.y  # sonst nichts ändern
  ))


# 6. Ergebnis speichern
write_csv2(df_coords, here("output", "district_mapping_with_coords_joined.csv"))


