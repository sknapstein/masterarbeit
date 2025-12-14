library(here)
library(ggplot2)
library(sf)



ntl_tali <- readRDS(here("output", "cache", "ntl_tali.rds"))

ntl_tali <- ntl_tali %>%
  mutate(
    tali_cont_bin = case_when(
      tali_value == 1 ~ 1,
      TRUE ~ 0
    )
  )


ntl_tali %>% 
  count(tali_cont_bin)


# Daten laden (ersetze ntl_tali ggf. durch deinen Objektnamen)
# Karte 1: tali_value
map_tali_cont <- ggplot(ntl_tali) +
  geom_sf(aes(fill = tali_value), color = "white", size = 0.1) +
  scale_fill_gradientn(
    colours = c("#d73027", "#fc8d59", "#fee08b", "#4575b4"),
    values = scales::rescale(c(1, 2, 3, 4)),
    breaks = c(1, 2, 3, 4),
    labels = c(
      "Taliban controlled as of April 8",
      "Taliban seized since May 1",
      "Contested",
      "Government controlled"
    ),
    na.value = "grey80"
  ) +
  ggspatial::annotation_scale( pad_x = unit(9, "cm"),
                               pad_y = unit(0, "cm")) +
    theme_minimal() +
  theme(legend.position = "bottom", legend.key.width = unit(2.7, "cm")) +
  labs(fill = "Status")

ggsave(
  filename = here("output", "desc_maps", "district_status_continuous.png"),
  plot = map_tali_cont, width = 8, height = 6, dpi = 300
)

# Karte 2: tali_cont_bin
map_tali_cont_bin <- ggplot(data = ntl_tali) +
  geom_sf(aes(fill = as.factor(tali_cont_bin)), color = "white", size = 0.1) +
  scale_fill_manual(
    values = c("0" = "#A38A8C", "1" = "#d73027"),
    labels = c("0" = "Government or contested", "1" = "Taliban as of May 1"),
    na.value = "grey80"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom") +
  labs(title = "District status (Binary)", fill = "Controlled by")

ggsave(
  filename = here("output", "desc_maps", "district_status_categorical.png"),
  plot = map_tali_cont_bin, width = 8, height = 6, dpi = 300
)
