library(tidyverse)
library(sf)
library(ggplot2)
library(viridis)# für schöne Farbskalen
library(here)
library(viridis)
library(ggspatial)


d_gadm_joined_final <- readRDS(here("output", "cache", "d_gadm_joined_final.rds"))

# Anzahl der 0-Werte in der Spalte 2020
sum(d_gadm_joined_final$`2020` == 0, na.rm = TRUE)

# Werte extrahieren
vals_2020 <- d_gadm_joined_final$`2020`

# Min > 0
min_over_zero <- min(vals_2020[vals_2020 > 0], na.rm = TRUE)

# Max
max_value <- max(vals_2020, na.rm = TRUE)

min_over_zero
max_value



# Histogramm der 2020-POPPY-Spalte
histogram_2020 <- d_gadm_joined_final %>%
  st_drop_geometry() %>%
  ggplot(aes(x = `2020`)) +
  geom_histogram(bins = 30, color = "white") +
  labs(
    x = "Poppy cultivation area values in 2020",
    y = "Count"
  ) +
  theme_minimal()


ggsave(
  filename = "histogram_poppy_2020.png",
  plot = histogram_2020,
  path = here("output", "desc_maps"),
  width = 7,
  height = 6,
  dpi = 300
)






# Karte mit binären treatment definitionen

# Binäre Variable erstellen
plot_poppy_2020_bin <- d_gadm_joined_final %>%
  mutate(
    poppy_bin = if_else(`2020` > 0, 1, 0)
  ) %>%
  ggplot() +
  geom_sf(aes(fill = factor(poppy_bin)), color = "white") +
  scale_fill_manual(
    values = c("0" = "grey", "1" = "green"),
    labels = c(
      "0" = "No poppy cultivation",
      "1" = "Poppy cultivation > 0 ha"
    ),
    name = "Poppy (2020)"
  ) +
  labs(
    x = NULL,
    y = NULL
  ) +
  ggspatial::annotation_scale( pad_x = unit(9, "cm"),
                               pad_y = unit(0, "cm")) +
    theme_minimal() +
  theme(
    legend.position = "bottom",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

plot_poppy_2020_bin

ggsave(
  filename = "poppy_map_2020_bin.png",
  plot = plot_poppy_2020_bin,
  path = here("output", "desc_maps"),
  width = 7,
  height = 6,
  dpi = 300
)


d_gadm_joined_final %>%
  mutate(poppy_bin = if_else(`2020` > 0, 1, 0)) %>%
  count(poppy_bin)


# Karte erstellen
plot_poppy_2020 <- d_gadm_joined_final %>%
  ggplot() +
  geom_sf(aes(fill = `2020`), color = "white", size = 0.1) +
  scale_fill_viridis_c(
    name = "Poppy (ha)",
    option = "C",
    trans = "sqrt"  # für bessere visuelle Verteilung
  ) +
  ggspatial::annotation_scale( pad_x = unit(9, "cm"),
                               pad_y = unit(0, "cm")) +
    theme_minimal()

# Karte speichern
ggsave(
  filename = here("output", "desc_maps", "poppy_2020_map.png"),
  plot = plot_poppy_2020,
  width = 8, height = 6, dpi = 300
)

# mit log scale

plot_poppy_2020 <- d_gadm_joined_final %>%
  ggplot() +
  geom_sf(
    aes(fill = `2020`),
    color = "white",
    size = 0.1
  ) +
  scale_fill_viridis_c(
    name = "Poppy (ha)",
    option = "C",
    trans = "log10",
    labels = scales::label_number(big.mark = ","),
        na.value = "grey80"
  ) +
  ggspatial::annotation_scale(
    pad_x = unit(9, "cm"),
    pad_y = unit(0, "cm")
  ) +
  theme_minimal()

ggsave(
  filename = here("output", "desc_maps", "poppy_2020_map_log_scale.png"),
  plot = plot_poppy_2020,
  width = 8,
  height = 6,
  dpi = 300
)



### Das GLEICHE MIT LOG ####

plot_poppy_log <- d_gadm_joined_final %>%
  ggplot() +
  geom_sf(aes(fill = log(`2020` + 1)), color = "white", size = 0.1) +
  scale_fill_viridis_c(
    name = "ln(Poppy + 1)",
    option = "C"
  ) +
  ggspatial::annotation_scale( pad_x = unit(9, "cm"),
                               pad_y = unit(0, "cm")) +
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
  ) +
  ggspatial::annotation_scale( pad_x = unit(9, "cm"),
                               pad_y = unit(0, "cm")) +
  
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

