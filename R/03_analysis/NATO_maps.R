library(ggplot2)
library(here)
library(dplyr)
library(ggpattern)
library(sf)
library(ggspatial)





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
      "military" = "Hosting at least one installation"
    )
  ) +
  ggspatial::annotation_scale( pad_x = unit(9, "cm"),
                               pad_y = unit(0, "cm")) +
  theme_minimal() +
  labs(
    fill = "Presence"
  )

ggsave(
  filename = here("output", "desc_maps", "military_presence_map.png"),
  plot = military_map,
  width = 10,
  height = 8
)


# n zählen

gadm_with_military %>% 
  count(any_military)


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

ntl_tali <- readRDS(here("output", "cache", "ntl_tali.rds"))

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


library(ggpattern)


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
    subtitle = "Kombinierte Darstellung nach Distrikt"
  )

# Karte speichern
ggsave(
  filename = here("output", "desc_maps", "taliban_military_fullmap_april.png"),
  plot = tali_mili_map,
  width = 10,
  height = 8,
  dpi = 300
)


# neue karte mit schaffrierungen 
library(ggpattern)

tali_mili_map <- ggplot() +
  # 1️⃣ Hintergrund
  geom_sf(data = gadm_mili_tali, fill = "gray90", color = NA) +
  
  # 2️⃣ Taliban only (rot, keine Schraffur)
  geom_sf(
    data = gadm_mili_tali %>%
      filter(tali_value == 1 & full_overlap != 1 & border_overlap != 1),
    fill = "red",
    color = NA
  ) +
  
  # 3️⃣ Taliban + full_overlap → rot gefüllt, blaue gestrichelte Schraffur
  geom_sf_pattern(
    data = gadm_mili_tali %>% filter(tali_value == 1 & full_overlap == 1),
    aes(pattern = "stripe"),
    fill = "red",
    color = "grey",                    # Randfarbe der Distrikte
    pattern_color = "blue",            # Farbe der Schraffur
    pattern_fill = "red",              # Hintergrundfarbe
    pattern_density = 0.5,
    pattern_spacing = 0.03,
    pattern_angle = 45,                # Diagonal
    pattern_linetype = "longdash",
    size = 0.3
  ) +
  
  # 4️⃣ Taliban + border_overlap → rot gefüllt, lila Schraffur
  geom_sf_pattern(
    data = gadm_mili_tali %>% filter(tali_value == 1 & border_overlap == 1 & full_overlap != 1),
    aes(pattern = "circle"),
    fill = "red",
    color = "grey",
    pattern_color = "purple",
    pattern_fill = "red",
    pattern_density = 0.5,
    pattern_spacing = 0.03,
    pattern_angle = -45,               # andere Richtung
    pattern_linetype = "dotted",
    size = 0.3
  ) +
  
  # 5️⃣ Nur military (ohne Taliban) → blau gefüllt
  geom_sf(
    data = gadm_mili_tali %>% filter(tali_value != 1 & military_present == 1),
    fill = "blue",
    color = "grey"
  ) +
  
  geom_sf(
    data = gadm_mili_tali %>% filter(tali_value != 1 & border_military == 1),
    fill = "purple",
    color = "grey"
  ) +
  
  # Formatierung
  theme_minimal() +
  theme(
    legend.position = "none",
    panel.background = element_rect(fill = "black", color = NA),
    plot.background = element_rect(fill = "black", color = NA)
  ) +
  labs(
    title = "Taliban Control and NATO Military Presence (April 2021)",
    subtitle = "Combined district-level depiction with overlap patterns"
  )

tali_mili_map

ggsave(
  filename = here("output", "desc_maps", "tali_nato_cont_map_april.png"),
  plot = tali_mili_map,
  width = 10,
  height = 8,
  dpi = 300
)

library(ggplot2)
library(ggpattern)
library(dplyr)

# Dummy-Datensatz für Legende (enthält nur die Füllfarben und Labels)
legend_data <- data.frame(
  category = factor(
    c("Taliban controlled (April 2021)", "NATO installation (or bordering)"),
    levels = c("Taliban controlled (April 2021)", "NATO installation (or bordering)")
  ),
  x = c(0, 1),
  y = c(0, 1)
)

tali_mili_bin_map <- ggplot() +
  # 1️⃣ Hintergrund
  geom_sf(data = gadm_mili_tali, fill = "gray90", color = NA) +
  
  # 2️⃣ Taliban only (rot, keine Schraffur)
  geom_sf(
    data = gadm_mili_tali %>%
      filter(tali_value == 1 & full_overlap != 1 & border_overlap != 1),
    aes(fill = "Taliban controlled (April 2021)"),
    color = NA
  ) +
  
  # 3️⃣ Taliban + Overlaps → rot gefüllt, blau schraffiert
  geom_sf_pattern(
    data = gadm_mili_tali %>%
      filter(tali_value == 1 & (full_overlap == 1 | border_overlap == 1)),
    pattern = "stripe",
    fill = "red",
    color = "grey",
    pattern_color = "blue",
    pattern_fill = "red",
    pattern_density = 0.5,
    pattern_spacing = 0.03,
    pattern_angle = 45,
    pattern_linetype = "longdash",
    size = 0.3
  ) +
  
  # 4️⃣ Nur military (ohne Taliban) → blau gefüllt
  geom_sf(
    data = gadm_mili_tali %>% filter(tali_value != 1 & any_military == 1),
    aes(fill = "NATO installation (or bordering)"),
    color = "grey"
  ) +
  
  # 5️⃣ Farblegende
  scale_fill_manual(
    name = NULL,
    values = c(
      "Taliban controlled (April 2021)" = "red",
      "NATO installation (or bordering)" = "blue"
    )
  ) +
    # Formatierung
  ggspatial::annotation_scale( pad_x = unit(9, "cm"),
                               pad_y = unit(0, "cm")) +
    theme_minimal() +
  theme(
    legend.position = "bottom",
    panel.background = element_blank(),
    plot.background  = element_blank(),
    legend.background = element_blank(),
    legend.text = element_text(color = "black")) +
  labs(
  )

tali_mili_bin_map



ggsave(
  filename = here("output", "desc_maps", "tali_nato_bin_map_april.png"),
  plot = tali_mili_bin_map,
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
