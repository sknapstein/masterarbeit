library(fixest)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(broom)
library(readr)
library(here)

ntl_poppy <- readRDS(here("output", "cache", "ntl_poppy.rds"))


cutoffs <- c(10, 50, 170, 500, 1000)

# Zielordner sicherstellen
dir.create(here("output", "did_poppy"), showWarnings = FALSE, recursive = TRUE)

# Ergebnisse für alle Cutoffs sammeln
ev_st_poppy <- map_df(cutoffs, function(cutoff) {
  ntl_poppy_data <- ntl_poppy %>%
    mutate(dummy_poppy = ifelse(`2020` > cutoff, 1, 0)) %>%
    select(GID_2, dummy_poppy, starts_with("NTL_")) %>%
    pivot_longer(
      cols = starts_with("NTL_"),
      names_to = "year",
      names_pattern = "NTL_(\\d{4})_avg_masked_mean",
      values_to = "ntl"
    ) %>%
    mutate(
      year = as.integer(year),
      event_time = year - 2021,
      ln_ntl = log(ntl + 1)
    ) %>%
    filter(year %in% 2018:2023)
  
  model <- feols(
    ln_ntl ~ i(event_time, dummy_poppy, ref = -1) | GID_2 + year,
    data = ntl_poppy_data,
    cluster = ~GID_2
  )
  
  tidy(model) %>%
    filter(grepl("event_time::", term)) %>%
    mutate(
      event_time = as.integer(gsub("event_time::(\\-?\\d+):dummy_poppy", "\\1", term)),
      cutoff = cutoff,
      signif = case_when(
        p.value < 0.001 ~ "***",
        p.value < 0.01 ~ "**",
        p.value < 0.05 ~ "*",
        p.value < 0.1 ~ ".",
        TRUE ~ ""
      )
    ) %>%
    select(cutoff, event_time, estimate, std.error, p.value, signif)
})

# Tabelle speichern
write_csv(ev_st_poppy, here("output", "did_poppy", "event_study_all_cutoffs_ref2020.csv"))

# Plot erstellen
plot_all <- ggplot(ev_st_poppy, aes(x = factor(cutoff), y = estimate, fill = factor(event_time))) +
  geom_col(position = "dodge") +
  geom_errorbar(
    aes(ymin = estimate - 1.96 * std.error, ymax = estimate + 1.96 * std.error),
    position = position_dodge(0.9),
    width = 0.2
  ) +
  geom_text(
    aes(label = signif),
    position = position_dodge(0.9),
    vjust = -0.5,
    size = 5
  ) +
  labs(
    title = "Development of Poppy Districts by different Cutoff values",
    x = "Cutoff Value (number of poppy ha in 2020)",
    y = "Estimated Effect on log(NTL + 1)",
    fill = "Years after Taliban Takeover 2021"
  ) +
  theme_minimal(base_family = "sans") +
  theme(
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA)
  )

# Plot speichern
ggsave(
  filename = "event_study_cutoff_comparison_ref2020.png",
  plot = plot_all,
  path = here("output", "did_poppy"),
  width = 8,
  height = 5,
  dpi = 300
)

#ERGEBNIS
# NICHT SIGNIFIKANT
# AUßER BEI EINEM SCHWELLWERT VON 500 UND 1000. 
## INTERPRETATION: NUR FÜR DISTRIKTE MIT SEHR GROßEM ANBAU GIBT ES EINEN KLEINEN EFFEKT.
## ESTIMATE IST CA. 0,008

## schöner satz
### "In areas with substantial poppy cultivation before the Taliban takeover (defined as having more than 500 ha of poppy cultivation in 2020), nighttime light intensity in 2022 was approximately 0.83% higher compared to areas without such cultivation, controlling for location and year fixed effects. This difference is small but statistically significant (p ≈ 0.031)."