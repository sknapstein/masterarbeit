library(tidyverse)
library(sf)
library(ggplot2)
library(viridis)# für schöne Farbskalen
library(here)
library(viridis)

d_gadm_joined_final <- readRDS(here("output", "cache", "d_gadm_joined_final.rds"))

# Karte erstellen
plot_poppy_2020 <- d_gadm_joined_final %>%
  ggplot() +
  geom_sf(aes(fill = `2020`), color = "white", size = 0.1) +
  scale_fill_viridis_c(
    name = "Poppy (ha)",
    option = "C",
    trans = "sqrt"  # für bessere visuelle Verteilung
  ) +
  labs(
    title = "Opium Poppy Cultivation in 2020",
    subtitle = "Estimated hectares per district",
    caption = "Source: UNODC"
  ) +
  theme_minimal()

# Karte speichern
ggsave(
  filename = here("output", "desc_maps", "poppy_2020_map.png"),
  plot = plot_poppy_2020,
  width = 8, height = 6, dpi = 300
)

### Das GLEICHE MIT LOG ####

plot_poppy_log <- d_gadm_joined_final %>%
  ggplot() +
  geom_sf(aes(fill = log(`2020` + 1)), color = "white", size = 0.1) +
  scale_fill_viridis_c(
    name = "log(Poppy + 1)",
    option = "C"
  ) +
  labs(
    title = "Log-Scaled Opium Poppy Cultivation (2020)",
    subtitle = "log(hectares + 1) per district",
    caption = "Source: UNODC"
  ) +
  theme_minimal()

# Karte speichern
ggsave(
  filename = here("output", "desc_maps", "poppy_2020_log_map.png"),
  plot = plot_poppy_log,
  width = 8, height = 6, dpi = 300
)


#### Das gleiche mit Relative Poppy Anbau Fläche

ntl_poppy_arable <- readRDS(here("output", "cache", "ntl_poppy_arable.rds"))
ntl_poppy_arable <- ntl_poppy_arable %>% select(-geometry)
# geometry wieder hinzufügen
#  nur Schlüssel + Geometrie extrahieren
d_gadm_geom <- d_gadm_joined_final %>%
  select(GID_2)        # nur den Schlüssel
d_gadm_geom$geometry <- st_geometry(d_gadm_joined_final)  # Geometrie manuell anhängen
ntl_poppy_arable_sf <- left_join(
  d_gadm_geom,
  ntl_poppy_arable,
  by = "GID_2"
)



# Karte erstellen
plot_poppy__arable_2020 <- ntl_poppy_arable_sf %>%
  ggplot() +
  geom_sf(aes(fill = `2020_per_arable_ha`), color = "white", size = 0.1) +
  scale_fill_viridis_c(
    name = "Poppy cultivation per arable land",
    option = "C",
    trans = "sqrt"  # für bessere visuelle Verteilung
  ) +
  labs(
    title = "Opium Poppy Cultivation in 2020",
    subtitle = "Estimated poppy cultivation (ha) divided by area equipped for irrigation (ha) at the district level",
    caption = "Source: UNODC, FAO"
  ) +
  theme_minimal()

# Karte speichern
ggsave(
  filename = here("output", "desc_maps", "poppy_arable_2020_map.png"),
  plot = plot_poppy__arable_2020,
  width = 8, height = 6, dpi = 300
)

## Deskriptive Fakten darüber


ntl_poppy_arable_sf %>%
  ggplot(aes(y = `2020_per_arable_ha`)) +
  geom_boxplot(fill = "orange", alpha = 0.6) +
  labs(
    title = "Distribution of poppy cultivation per arable hectare (2020)",
    y = "Poppy cultivation / arable land (ha/ha)"
  ) +
  theme_minimal()


# man sieht den boxplot gar nicht weil meisten werte null sind also auch der median
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
# 0.00000 0.00000 0.00000 0.06447 0.01155 2.27604 


### ACHTUNG ####

# Es gibt jeweils ein paar Distrikte (2-5) bei denen Die Poppy, Anbaufläche die totalten Fläche des arable Land überschreitet
# Das ist erstmal irritierend.
# Könnte daran liegen, dass die arable land Daten auf census-based inventory aus 1967 stammt und nur mit Landcover maps bis 2002 aktulisiert wurde. Deswegen könnte die Anbaufläche (zB durch neue Technologie) unterschätzt sein.

