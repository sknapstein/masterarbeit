
library(here)
library(sf)
library(dplyr)
library(tidyr)
library(fixest)
library(ggplot2)
library(stringr)


sf_ntl_annu_final <- readRDS(here("output", "cache", "sf_ntl_annu_final.rds"))
sf_ntl_quarterly <- readRDS(here("output", "cache", "sf_ntl_quarterly.rds"))
gadm_with_military <- readRDS(here::here("output","cache", "gadm_with_military.rds"))


# ich muss erst joinen mit NTL

ntl_year_NATO <- left_join(
  gadm_with_military,
  sf_ntl_annu_final %>%
    st_drop_geometry() %>%  # Geometrie entfernen
    select(GID_2, starts_with("NTL_")),
  by = "GID_2"
)


# 1. Daten umformen
did_data_nato <- ntl_year_NATO %>%
  select(GID_2, GID_1, any_military, starts_with("NTL_")) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = "year",
    names_pattern = "NTL_(\\d{4})_avg_masked_mean",
    values_to = "ntl"
  ) %>%
  mutate(
    year       = as.integer(year),
    time_id    = as.character(year),      # Jahresfixeffekte
    ln_ntl     = log(ntl + 1),
    post_2021  = if_else(year >= 2021, 1, 0),
    treat_post = any_military * post_2021,
    event_time = year - 2021
  )

# 2. DiD-Modell (klassisch, ein Treatment-Effekt)
did_nato <- feols(
  ln_ntl ~ treat_post | GID_2 + time_id,
  data    = did_data_nato,
  cluster = ~GID_1
)

# 3. Ergebnis anzeigen
summary(did_nato)

#Speichern?
library(modelsummary)

modelsummary(
  did_nato,
  output = here("output", "nato", "nato_ntl_year_2021_DiD.tex"),
  stars = TRUE,
  gof_omit = "IC|Log|Adj|Within|Pseudo|Std.Errors"
)

#-----------
#Event Study Year
#-----------

did_data_nato_event <- did_data_nato %>%
  filter(year %in% 2018:2024)


# 2. Event Study Modell (Referenz = 2020 → event_time = -1)
event_model_nato <- feols(
  ln_ntl ~ i(event_time, any_military, ref = -1) | GID_2 + year,
  data    = did_data_nato_event,
  cluster = ~GID_1
)

summary(event_model_nato)

# Darstellungen

png(
  filename = here("output", "nato", "nato_ntl_year_EvSt_2021.png"),
  width = 8, height = 5, units = "in", res = 300
)

iplot(
  event_model_nato,
  ref.line = 0,
  xlab = "Treatment in 2021 (year 0)",
  main = "Event Study: Effect of NATO Presence on NTL"
)

dev.off()



#-----------
#Quarterly Event Study
#-----------


ntl_quart_NATO <- left_join(
  gadm_with_military,
  sf_ntl_quarterly %>%
    st_drop_geometry() %>%  # Geometrie entfernen
    select(GID_2, starts_with("NTL_")),
  by = "GID_2"
)

# 1. Daten vorbereiten
did_data_quart_nato <- ntl_quart_NATO %>%
  pivot_longer(
    cols = starts_with("NTL_20"),
    names_to = c("year", "quarter"),
    names_pattern = "^NTL_(\\d{4})Q(\\d)$",
    values_to = "ntl"
  ) %>%
  mutate(
    year        = as.integer(year),
    quarter     = as.integer(quarter),
    time_id     = paste0(year, "Q", quarter),
    ln_ntl      = log(ntl + 1),
    event_time  = (year - 2021) * 4 + (quarter - 3)  # Q3/2021 = 0
  ) %>%
  filter(event_time >= -8, event_time <= 8)

# 2. Event Study Modell
event_model_quart_nato <- feols(
  ln_ntl ~ i(event_time, any_military, ref = -1) | GID_2 + time_id,
  data    = did_data_quart_nato,
  cluster = ~GID_1
)

summary(event_model_quart_nato)

#Grafik speichern


png(
  filename = here("output", "nato", "nato_ntl_quart_EvSt_2021Q3.png"),
  width = 8, height = 5, units = "in", res = 300
)

iplot(
  event_model_quart_nato,
  ref.line = 0,
  xlab = "Quarters relative to Treatment in Q3 2021 (ref = Q2 2021)",
  main = "Event Study: Effects of prior NATO Presence on NTL (Quarterly)"
)

dev.off()
