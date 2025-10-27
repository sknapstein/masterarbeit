library(dplyr)
library(tidyr)
library(fixest)
library(ggplot2)
library(broom)
library(readr)
library(here)


# erstmal muss ich einen grenzwert festsetzen

# okay kurze erklärung
# Value scheint wohl der Kontrollstatus zu sein
# 4 = Government controlled (August 8 '21)
# 3 = Contested (August 8 '21)
# 2 = Taliban controlled since May 1
# 1 = Taliban controlled since April 8
# mein grenzwert wäre 

ntl_tali <- readRDS(here("output", "cache", "ntl_tali.rds"))

ntl_tali_1 <- ntl_tali %>%
  mutate(
    tali_cont_bin = case_when(
      tali_value == 1 ~ 1,
      TRUE ~ 0
    )
  )

## unten einen Satz den man so auch in die MA schreiben könnte.
# Districts were classified as Taliban-controlled (1) if their average control value was 1,
# indicating an early Taliban presence since April 8 2021 (before the offensive in XYZ). An earlier presence would lead to more time for the population and economy of the district to adapt to the policies of the Taliban. Districts with mean > 2 were considered not controlled by the Taliban (0).


# 1. Daten vorbereiten im Long Format
did_data_tali <- ntl_tali_1 %>%
  select(GID_2, GID_1, tali_cont_bin,
         NTL_2020_avg_masked_mean, 
         NTL_2021_avg_masked_mean,
         NTL_2022_avg_masked_mean) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = "year",
    names_pattern = "NTL_(\\d{4})_avg_masked_mean",
    values_to = "ntl"
  ) %>%
  mutate(
    year = as.integer(year),
    post = ifelse(year >= 2021, 1, 0),
    ln_ntl = log(ntl + 1)  # log transformation to handle zeros
  )

# 2. Difference-in-Differences Modell schätzen
did_tali <- feols(
  ln_ntl ~ i(post, tali_cont_bin, ref = 0) | GID_2 + year,
  # hab ref = -1 gestellt und auf einmal geht der code nicht mehr
  
  data = did_data_tali,
  cluster = ~GID_2
)

summary(did_tali)

etable(did_tali, tex = TRUE, file = here("output", "tali", "tali_ntl_year_2021_DiD.tex"))

#html
etable(
  did_tali,
  tex = FALSE,               # → HTML statt LaTeX
  digits = 3,
  notes = "SE clustered at GID_1.",
  file = here::here("output", "tali", "tali_ntl_year_2021_DiD.html")
)


########


# Hier könnte man das ganze mit einem anderen Grenzwert für Taliban-Controlle durchführen


ntl_tali_2 <- ntl_tali %>%
  mutate(
    tali_cont_bin = case_when(
      tali_value <= 2 ~ 1,
      TRUE ~ 0
    )
  )

## unten einen Satz den man so auch in die MA schreiben könnte.
# Districts were classified as Taliban-controlled (1) if their average control value was ≤ 2,
# indicating consistent Taliban presence. Districts with mean > 2 were considered not controlled (0).


# 1. Daten vorbereiten im Long Format
did_data_tali_2 <- ntl_tali_2 %>%
  select(GID_2, GID_1, tali_cont_bin,
         NTL_2020_avg_masked_mean, 
         NTL_2021_avg_masked_mean,
         NTL_2022_avg_masked_mean) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = "year",
    names_pattern = "NTL_(\\d{4})_avg_masked_mean",
    values_to = "ntl"
  ) %>%
  mutate(
    year = as.integer(year),
    post = ifelse(year >= 2021, 1, 0),
    ln_ntl = log(ntl + 1)  # log transformation to handle zeros
  )

# 2. Difference-in-Differences Modell schätzen
did_tali_2 <- feols(
  ln_ntl ~ i(post, tali_cont_bin, ref = 0) | GID_2 + year,
  data = did_data_tali_2,
  cluster = ~GID_1
)

summary(did_tali_2)
