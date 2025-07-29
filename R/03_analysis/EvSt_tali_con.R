library(dplyr)
library(tidyr)
library(fixest)
library(broom)
library(here)
library(readr)


# 1. Long Format vorbereiten
did_data_tali <- ntl_tali %>%
  select(GID_2, tali_cont_bin,
         starts_with("NTL_")) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = "year",
    names_pattern = "NTL_(\\d{4})_avg_masked_mean",
    values_to = "ntl"
  ) %>%
  mutate(
    year = as.integer(year),
    ln_ntl = log(ntl + 1),  # log(0)-Schutz
    treat_year = if_else(tali_cont_bin == 1, 2021L, NA_integer_),  # nur für behandelte Distrikte gesetzt
    rel_year = year - treat_year  # wird bei Kontrollgruppe automatisch NA
  )

# 2. Event-Study: DiD über Zeit (Treatment vs. Control)
# Kontrollgruppen bleiben erhalten, rel_year ist dort NA → sauber
eventstudy_tali <- feols(
  ln_ntl ~ i(rel_year, ref = 0) | GID_2,
  data = did_data_tali,
  cluster = ~GID_2
)

# Only unit fixed effects (GID_2) are included.
# Time variation is captured by rel_year dummies;
# including both i(rel_year) and year fixed effects causes perfect collinearity.


# Only unit fixed effects (GID_2) are included.
# Time effects are captured via i(rel_year), so year fixed effects are not added separately.


# Speicherort festlegen
png(filename = here("output", "did_tali", "eventstudy_tali_plot.png"),
    width = 800, height = 600, res = 150)

iplot(eventstudy_tali,
      ref.line = 0,
      main = "Event Study: Taliban Control vs. Non-Controlled Districts",
      xlab = "Years relative to 2021",
      ylab = "Effect on log(NTL + 1)")


# Grafik schließen und speichern
dev.off()

# schriftliche ergebnisse

eventstudy_table <- tidy(eventstudy_tali, conf.int = TRUE) %>%
  filter(grepl("rel_year::", term)) %>%
  mutate(
    year_relative = as.integer(gsub("rel_year::", "", term)),
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01 ~ "**",
      p.value < 0.05 ~ "*",
      p.value < 0.1 ~ ".",
      TRUE ~ ""
    )
  ) %>%
  select(year_relative, estimate, std.error, conf.low, conf.high, p.value, signif)

print(eventstudy_table)

write_csv(eventstudy_table, here("output", "did_tali", "eventstudy_tali_manual.csv"))


