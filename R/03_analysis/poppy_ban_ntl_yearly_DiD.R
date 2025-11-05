# ich könnte nochmal testen ob es einen effekt gibt, nach den effektiven anti-drogen-maßnahmen, die 2023 ihre wirkung gezeigt haben

# ntl_poppy vereint beide datensätze

library(dplyr)
library(tidyr)
library(here)
library(fixest)
library(broom)
library(ggplot2)
library(readr)
library(modelsummary)
library(fixest)

ntl_poppy <- readRDS(here("output", "cache", "ntl_poppy.rds"))

ntl_poppy <- ntl_poppy %>%
  mutate(dummy_poppy_2021 = ifelse(`2021` > 0, 1, 0))  # Schwelle kannst du anpassen

# zeigt wie sich der datensatz danach durch die schwelle aufteilt, 1 fällt über die schwelle
table(ntl_poppy$dummy_poppy_2021, useNA = "ifany")
# 0   1 
#269  59 

#für 0 cutoff
# 0   1 
# 186 142 




# Long-Format
did_data_ban_22 <- ntl_poppy %>%
  # GID_1 für Clustering mitnehmen, falls vorhanden
  select(GID_1, GID_2, dummy_poppy_2021, starts_with("NTL_")) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = "year",
    names_pattern = "NTL_(\\d{4})_avg_masked_mean",
    values_to = "ntl"
  ) %>%
  mutate(
    year   = as.integer(year),
    ln_ntl = log(ntl + 1),
    treated = dummy_poppy_2021,
    post    = ifelse(year >= 2022, 1, 0),  # Ban April 2022 -> ab 2022 "post"
    time_fe    = factor(year),
    district_fe = factor(GID_2)
  ) %>%
  filter(year %in% c(2021, 2023))  # Pre (2020, 2021), Post (2022-2024)

# -------------------------------------------------------------------
# 2) DiD-Schätzung (TWFE)
#    Hinweis: treated und post werden von FEs absorbiert (normal).
#    Der identifizierte Effekt ist treated:post.
# -------------------------------------------------------------------

did_ban_22 <- feols(
  ln_ntl ~ i(post, treated, ref = 0)| district_fe + time_fe,
  data    = did_data_ban_22,
  cluster = ~ GID_1   # Provinzebene
)

# Konsolenübersicht
summary(did_ban_22)


#TEX
etable(
  did_ban_22,
  digits = 3,
  tex     = TRUE,
  file    = here("output",  "poppy_ban", "poppy_ban_ntl_year_2022_DiD.tex"))


####
# Das gleiche nochmal für 2023 als Treatmen!
####

ntl_poppy <- ntl_poppy %>%
mutate(dummy_poppy_2022 = ifelse(`2022` > 0, 1, 0))

# Long-Format
did_data_ban_23 <- ntl_poppy %>%
  # GID_1 für Clustering mitnehmen, falls vorhanden
  select(GID_1, GID_2, dummy_poppy_2022, starts_with("NTL_")) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = "year",
    names_pattern = "NTL_(\\d{4})_avg_masked_mean",
    values_to = "ntl"
  ) %>%
  mutate(
    year   = as.integer(year),
    ln_ntl = log(ntl + 1),
    treated = dummy_poppy_2022,
    post    = ifelse(year >= 2023, 1, 0),  # Ban April 2022 -> ab 2022 "post"
    time_fe    = factor(year),
    district_fe = factor(GID_2)
  ) %>%
  filter(year %in% c(2022, 2024)) 

# DiD Schätzung

did_ban_23 <- feols(
  ln_ntl ~ i(post, treated, ref = 0)| district_fe + time_fe,
  data    = did_data_ban_23,
  cluster = ~ GID_1   # Provinzebene
)

# Konsolenübersicht
summary(did_ban_23)

#TEX
etable(
  did_ban_23,
  digits = 3,
  tex     = TRUE,
  file    = here("output",  "poppy_ban", "poppy_ban_ntl_year_2023_DiD.tex"))




####### Event Study in einem anderen Dokument
# --> poppy_ban_ntl_loop_treat_22

#### überpfüfung

did_data_ban %>%
  select(-geometry) %>%
  group_by(year) %>%
  summarise(Anzahl = n())
