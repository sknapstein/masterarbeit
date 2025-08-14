library(ggplot2)
library(here)
library(dplyr)
library(ggpattern)



gadm_with_military <- readRDS(here::here("output","cache", "gadm_with_military.rds"))

# ich will auch alle distrikte klassifizieren, die angrenzen

mil_districts <- gadm_with_military %>%
  filter(military_present == 1)


# Index der Distrikte im Gesamtdatensatz, die von Militär-Distrikten berührt werden
neighbor_index_list <- st_touches(mil_districts, gadm_with_military)

# Alle Indizes extrahieren (können mehrfach vorkommen, daher unique)
neighbor_rows <- unique(unlist(neighbor_index_list))

# Diese dürfen aber nicht selbst Militärstandorte sein:
military_rows <- which(gadm_with_military$military_present == 1)
border_only_rows <- setdiff(neighbor_rows, military_rows)

# Jetzt korrekt markieren:
gadm_with_military$border_military <- 0
gadm_with_military$border_military[border_only_rows] <- 1

# Kombination:
gadm_with_military$any_military <- pmax(
  gadm_with_military$military_present,
  gadm_with_military$border_military
)

### SPEICHERN ###

saveRDS(gadm_with_military, here::here("output", "cache", "gadm_with_military.rds"))


# Create directory if it doesn't exist
dir.create(here("output", "desc_maps"), showWarnings = FALSE, recursive = TRUE)

gadm_with_military <- gadm_with_military %>%
  mutate(
    presence_type = case_when(
      military_present == 1 ~ "military",
      border_military == 1 ~ "bordering",
      TRUE ~ "none"
    )
  )

military_map <- ggplot(gadm_with_military) +
  geom_sf(aes(fill = presence_type), color = "white", size = 0.1) +
  scale_fill_manual(
    values = c(
      "none" = "gray90",
      "bordering" = "lightblue",
      "military" = "blue"
    ),
    name = "NATO Presence",
    labels = c(
      "none" = "No installation",
      "bordering" = "Adjacent to installation",
      "military" = "At least one installation"
    )
  ) +
  theme_minimal() +
  labs(
    title = "Presence of Military Installations by District",
    subtitle = "Based on NATO-related facilities in Afghanistan",
    fill = "Presence"
  )

ggsave(
  filename = here("output", "desc_maps", "military_presence_map.png"),
  plot = military_map,
  width = 10,
  height = 8
)


# ========================================
# OPTIONALE ERWEITERUNG: Radiusbasierte Einflussmodellierung
# ========================================

# Hinweis: Der genaue Standort der Militärstützpunkte innerhalb der Distrikte ist unbekannt.
# Daher sind zwei alternative Modellierungen des Einflussgebiets denkbar:

# ----------------------------------------
# OPTION A: Radius um den Distrikt-Zentroid
# ----------------------------------------
# Modelliert den Einflussbereich als Puffer um die geometrische Mitte des Distrikts.
# Vorteile: gezielter, besser für Punktmodellierung. Nachteil: Lageungenauigkeit bei großen Distrikten.

# mil_districts_centroid <- gadm_proj[gadm_proj$military_present == 1, ] %>%
#   st_centroid()
# buffer_centroid <- st_buffer(mil_districts_centroid, dist = 15000)  # z. B. 15 km Radius
# in_radius_centroid <- st_intersects(gadm_proj, buffer_centroid, sparse = FALSE)
# gadm_proj$within_15km_centroid <- as.integer(rowSums(in_radius_centroid) > 0)

# ----------------------------------------
# OPTION B: Radius um gesamte Distriktfläche
# ----------------------------------------
# Modelliert den Einflussbereich als Puffer um die komplette Fläche der betroffenen Distrikte.
# Vorteil: konservative, großzügige Modellierung. Nachteil: mögliche Überschätzung bei großen Distrikten.

# mil_districts <- gadm_proj[gadm_proj$military_present == 1, ]
# buffer_area <- st_buffer(mil_districts, dist = 15000)
# in_radius_area <- st_intersects(gadm_proj, buffer_area, sparse = FALSE)
# gadm_proj$within_15km_area <- as.integer(rowSums(in_radius_area) > 0)

# Beide Varianten liefern alternative Schätzungen des räumlichen Einflusses
# und können ggf. in einer Sensitivitätsanalyse verglichen werden.


#-------------------

# so jetzt würde ich mir gerne die überlappungen mit tali districts angucken

ntl_tali <- readRDS(here("output", "ntl_tali.rds"))

ntl_tali_subset <- ntl_tali %>%
  st_drop_geometry() %>%
  select(NAME_1, NAME_2, tali_value)

gadm_mili_tali <- gadm_with_military %>%
  left_join(ntl_tali_subset, by = c("NAME_1", "NAME_2"))

gadm_mili_tali %>%
  count(!is.na(tali_value), name = "n")  # zeigt dir, wie viele Distrikte `tali_value` haben

# überschneidungen mit tali_value 1 (wo die taliban im april schon waren)

gadm_mili_tali <- gadm_mili_tali %>%
  mutate(
    full_overlap = as.integer(tali_value == 1 & military_present == 1),
    border_overlap = as.integer(tali_value == 1 & border_military == 1)
  )




tali_mili_map <- ggplot() +
  # 1. Hintergrund: alle grau
  geom_sf(data = gadm_mili_tali, fill = "gray90", color = NA) +
  
  # 2. Taliban-only (tali_value == 1, ohne Overlap)
  geom_sf(
    data = gadm_mili_tali %>% filter(tali_value == 1 & full_overlap != 1 & border_overlap != 1),
    fill = "red", color = NA
  ) +
  
  # 3. Taliban + full_overlap → rot + blaue gestrichelte Linie
  geom_sf(
    data = gadm_mili_tali %>% filter(tali_value == 1 & full_overlap == 1),
    fill = "red", color = "blue", linetype = "longdash", size = 0.4
  ) +
  
  # 4. Taliban + border_overlap → rot + dickere blaue Punktlinie
  geom_sf(
    data = gadm_mili_tali %>% filter(tali_value == 1 & border_overlap == 1 & full_overlap != 1),
    fill = "red", color = "blue", linetype = "dotted", size = 0.6
  ) +
  
  
  # 6. Militärpräsenz (lila Umrandung)
  geom_sf(
    data = gadm_mili_tali %>% filter(military_present == 1),
    fill = NA, color = "purple", size = 0.8
  ) +
  
  # 7. border_military → lila gestrichelte Umrandung
  geom_sf(
    data = gadm_mili_tali %>% filter(border_military == 1 & military_present != 1),
    fill = NA, color = "purple", linetype = "dashed", size = 0.5
  ) +
  
  # Formatierung
  theme_minimal() +
  theme(legend.position = "none") +
  labs(
    title = "Taliban-Kontrolle und NATO-Militärpräsenz im April 2021",
    subtitle = "Kombinierte Darstellung nach Distrikt",
    caption = "Daten: Eigene Auswertung"
  )

# Karte speichern
ggsave(
  filename = here("output", "desc_maps", "taliban_military_fullmap_april.png"),
  plot = tali_mili_map,
  width = 10,
  height = 8,
  dpi = 300
)


# mit späterer taliban präsenz


tali_mili_map_may <- ggplot() +
  # 1. Hintergrund: alle grau
  geom_sf(data = gadm_mili_tali, fill = "gray90", color = NA) +
  
  # 2. Taliban-only (tali_value == 1, ohne Overlap)
  geom_sf(
    data = gadm_mili_tali %>% filter(tali_value <= 2 & full_overlap != 1 & border_overlap != 1),
    fill = "red", color = NA
  ) +
  
  # 3. Taliban + full_overlap → rot + blaue gestrichelte Linie
  geom_sf(
    data = gadm_mili_tali %>% filter(tali_value <= 2 & full_overlap == 1),
    fill = "red", color = "blue", linetype = "longdash", size = 0.4
  ) +
  
  # 4. Taliban + border_overlap → rot + dickere blaue Punktlinie
  geom_sf(
    data = gadm_mili_tali %>% filter(tali_value <= 2 & border_overlap == 1 & full_overlap != 1),
    fill = "red", color = "blue", linetype = "dotted", size = 0.6
  ) +
  
  
  # 6. Militärpräsenz (lila Umrandung)
  geom_sf(
    data = gadm_mili_tali %>% filter(military_present == 1),
    fill = NA, color = "purple", size = 0.8
  ) +
  
  # 7. border_military → lila gestrichelte Umrandung
  geom_sf(
    data = gadm_mili_tali %>% filter(border_military == 1 & military_present != 1),
    fill = NA, color = "purple", linetype = "dashed", size = 0.5
  ) +
  
  # Formatierung
  theme_minimal() +
  theme(legend.position = "none") +
  labs(
    title = "Taliban-Kontrolle und NATO-Militärpräsenz im Mai 2021",
    subtitle = "Kombinierte Darstellung nach Distrikt",
    caption = "Daten: Eigene Auswertung"
  )

# Karte speichern
ggsave(
  filename = here("output", "desc_maps", "taliban_military_fullmap_May.png"),
  plot = tali_mili_map_may,
  width = 10,
  height = 8,
  dpi = 300
)





# alter Plot military presence
military_map <- ggplot(gadm_with_military) +
  geom_sf(aes(fill = factor(military_present)), color = "white", size = 0.1) +
  scale_fill_manual(
    values = c("0" = "gray90", "1" = "blue"),
    name = "NATO Presence",
    labels = c("No installation", "At least one installation")
  ) +
  theme_minimal() +
  labs(
    title = "Presence of Military Installations by District",
    subtitle = "Based on NATO-related facilities in Afghanistan",
    fill = "Presence"
  )

# Save
ggsave(
  here("output", "desc_maps", "map_military_presence.png"),
  military_map, width = 8, height = 6, dpi = 300
)

## zweite map mit farbverlauf

# Plot number of installations with improved blue gradient
military_presence_inte <- ggplot(gadm_with_military) +
  geom_sf(aes(fill = n_installations), color = "white", size = 0.1) +
  scale_fill_gradient(
    low = "#deebf7",     # helles Blau (bei wenigen)
    high = "#08306b",    # kräftiges Dunkelblau (bei vielen)
    na.value = "white",
    name = "Installations"
  ) +
  theme_minimal() +
  labs(
    title = "Number of NATO Installations by District",
    subtitle = "Darker blue indicates more installations",
    fill = "Installations"
  )

# Save the plot
ggsave(
  here("output", "desc_maps", "map_n_installations.png"),
  military_presence_inte, width = 8, height = 6, dpi = 300
)
