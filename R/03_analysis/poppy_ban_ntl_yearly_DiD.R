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
did_data_ban <- ntl_poppy %>%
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
  filter(year %in% 2020:2024)  # Pre (2020, 2021), Post (2022-2024)

# -------------------------------------------------------------------
# 2) DiD-Schätzung (TWFE)
#    Hinweis: treated und post werden von FEs absorbiert (normal).
#    Der identifizierte Effekt ist treated:post.
# -------------------------------------------------------------------

did_model <- feols(
  ln_ntl ~ treated * post | district_fe + time_fe,
  data    = did_data_ban,
  cluster = ~ GID_1   # Provinzebene
)

# Konsolenübersicht
summary(did_model)

# -------------------------------------------------------------------
# 3) Ergebnisse speichern: tidy-CSV + LaTeX-Tabelle
# -------------------------------------------------------------------
dir.create(here("output", "poppy_ban"), showWarnings = FALSE, recursive = TRUE)

did_results <- tidy(did_model)  # SE/VCOV bereits nach cluster im summary; tidy nutzt Modells VCOV
write_csv(did_results, here("output", "poppy_ban", "did_poppy_ban_yearly_2022.csv"))

# LaTeX-Tabelle (mit Sternchen, SE & p-Werten)
modelsummary(
  did_model,
  output    = here("output", "poppy_ban", "did_poppy_ban_yearly_table.tex"),
  statistic = c("({std.error})", "[{p.value}]"),
  stars     = TRUE,
  title     = "Difference-in-Differences: Effect of the 2022 Opium Ban on log(NTL + 1)"
)

# 1) HTML table for Quarto (HTML) ANPASSEN
etable(
  did_model,
  title   = "DiD estimation",
  notes   = "Robust SE clustered at province level (GID_1). FE: district_fe & time_fe.",
  fitstat = ~ r2 + n,
  se      = "cluster",
  cluster = ~ GID_1,
  tex     = FALSE,
  file    = here("output",  "poppy_ban", "poppy_ban_ntl_year_2021_DiD.html"),
  replace = TRUE)


#zwei punkte plot entfernt hier (brauch ich nicht oder?)


####### Event Study hier unten

did_data_ban <- ntl_poppy %>%
  select(GID_2, dummy_poppy_2021, starts_with("NTL_")) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = "year",
    names_pattern = "NTL_(\\d{4})_avg_masked_mean",
    values_to = "ntl"
  ) %>%
  mutate(
    year = as.integer(year),
    event_time = year - 2022,  # 2022 = Als die Maßnahmen veröffentlicht wurden
    ln_ntl = log(ntl + 1)
  ) %>%
  filter(year %in% 2020:2024)  # Fokus auf relevante Jahre


library(fixest)

event_model_ban <- feols(
  ln_ntl ~ i(event_time, dummy_poppy_2021, ref = -1) | GID_2 + year, #2021 ist Referenzjahr, da gab es offiziell noch keine Einschränkungen
  data = did_data_ban,
  cluster = ~GID_2
)

summary(event_model_ban)

iplot(
  event_model_ban,
  ref.line = 0,
  xlab = "Years relative to 2022, cutoff > 0 ha",
  main = "Event Study: Effect of the Poppy Ban on NTL"
)

# Speichern als PNG
png(
  filename = here("output", "poppy_ban", "DiD_poppy_ban_2022.png"),
  width = 8, height = 5, units = "in", res = 300
)

iplot(
  event_model_ban,
  ref.line = 0,
  xlab = "Years relative to 2022",
  main = "Event Study: Effect of the Poppy Ban on NTL"
)

dev.off()


# speichern der tabelle
install.packages("modelsummary")
library(modelsummary)

modelsummary(
  event_model_ban,
  output = here("output", "poppy_ban", "ev_st_ban_table.tex"),
  statistic = c("({std.error})", "[{p.value}]"),
  stars = TRUE,
  title = "Effect of the Poppy Ban on NTL"
)
