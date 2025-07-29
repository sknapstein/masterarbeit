#hier ntl daten mit poppy daten kombinieren
#poppy daten: 
d_gadm_joined_final <- readRDS(here("output", "cache", "d_gadm_joined_final.rds"))
                               
#ntl daten: sf_ntl_annu_final
# ich hab die datei als output gespeichert um immer wieder neues berechnen zu vermeiden
sf_ntl_annu_final <- readRDS(here("output", "cache", "sf_ntl_annu_final.rds"))

library(here)
library(dplyr)

# Sicherstellen, dass wir keine Duplikate produzieren
# Temporär die Kombination erzeugen
d_gadm_joined_final <- d_gadm_joined_final %>%
  mutate(join_key = paste(NAME_1, NAME_2, sep = "_"))



sf_ntl_annu_final <- sf_ntl_annu_final %>%
  mutate(join_key = paste(NAME_1, NAME_2, sep = "_"))

# Mergen (geometry erstmal weglassen, um Konflikte zu vermeiden)
ntl_poppy <- left_join(
  d_gadm_joined_final %>% select(-geometry),
  sf_ntl_annu_final %>% 
    st_drop_geometry() %>% 
    select(join_key, starts_with("NTL_")),
  by = "join_key"
)

saveRDS(ntl_poppy, file = here::here("output", "cache", "ntl_poppy.rds"))



# Optional: Geometry-Spalte wieder anhängen (aus dem ursprünglichen d_gadm_joined_final)
ntl_poppy <- ntl_poppy %>%
  mutate(geometry = d_gadm_joined_final$geometry)

