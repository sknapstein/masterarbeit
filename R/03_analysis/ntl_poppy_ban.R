# ich könnte nochmal testen ob es einen effekt gibt, nach den effektiven anti-drogen-maßnahmen, die 2023 ihre wirkung gezeigt haben

# ntl_poppy vereint beide datensätze

ntl_poppy <- ntl_poppy %>%
  mutate(dummy_poppy_2022 = ifelse(`2022` > 170, 1, 0))  # Schwelle kannst du anpassen

# zeigt wie sich der datensatz danach durch die schwelle aufteilt, 1 fällt über die schwelle
table(ntl_poppy$dummy_poppy_2022, useNA = "ifany")
# 0   1 
#269  59 

library(dplyr)
library(tidyr)

did_data_ban <- ntl_poppy %>%
  select(GID_2, dummy_poppy_2022, starts_with("NTL_")) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = "year",
    names_pattern = "NTL_(\\d{4})_avg_masked_mean",
    values_to = "ntl"
  ) %>%
  mutate(
    year = as.integer(year),
    event_time = year - 2022,  # 2022 = Jahr vor dem Bruch
    ln_ntl = log(ntl + 1)
  ) %>%
  filter(year %in% 2020:2024)  # Fokus auf relevante Jahre


library(fixest)

event_model_ban <- feols(
  ln_ntl ~ i(event_time, dummy_poppy_2022, ref = 0) | GID_2 + year,
  data = did_data_ban,
  cluster = ~GID_2
)

summary(event_model_ban)

iplot(
  event_model_ban,
  ref.line = 0,
  xlab = "Years relative to 2022",
  main = "Event Study: Effect of the Poppy Ban on NTL"
)

# Speichern als PNG
png(
  filename = here("output", "ev_st_poppy_ban", "ev_st_poppy_ban.png"),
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
  output = here("output", "ev_st_poppy_ban", "ev_st_ban_table.tex"),
  statistic = c("({std.error})", "[{p.value}]"),
  stars = TRUE,
  title = "Effect of the Poppy Ban on NTL"
)
