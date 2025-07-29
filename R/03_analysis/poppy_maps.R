library(tidyverse)
library(sf)
library(ggplot2)
library(viridis)# für schöne Farbskalen
library(here)

head(d_gadm_joined_final)


library(ggplot2)
library(sf)
library(viridis)
library(here)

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
