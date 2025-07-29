library(fixest)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)

# Schwellenwerte für das Dummy-Kriterium
cutoffs <- c(10, 50, 170, 500, 1000)

library(broom)

run_event_model <- function(cutoff) {
  ntl_poppy_ban_data <- ntl_poppy %>%
    mutate(dummy_poppy = ifelse(`2022` > cutoff, 1, 0)) %>%
    select(GID_2, dummy_poppy, starts_with("NTL_")) %>%
    pivot_longer(
      cols = starts_with("NTL_"),
      names_to = "year",
      names_pattern = "NTL_(\\d{4})_avg_masked_mean",
      values_to = "ntl"
    ) %>%
    mutate(
      year = as.integer(year),
      event_time = year - 2022,
      ln_ntl = log(ntl + 1)
    ) %>%
    filter(year %in% 2020:2024)
  
  model <- feols(
    ln_ntl ~ i(event_time, dummy_poppy, ref = 0) | GID_2 + year,
    data = ntl_poppy_ban_data,
    cluster = ~GID_2
  )
  
  tidy_model <- tidy(model)
  
  # Filter auf die zwei gewünschten Event-Zeiten
  tidy_model %>%
    filter(term %in% c("event_time::1:dummy_poppy", "event_time::2:dummy_poppy")) %>%
    mutate(
      cutoff = cutoff,
      event_time = ifelse(term == "event_time::1:dummy_poppy", 1, 2)
    ) %>%
    select(cutoff, event_time, estimate, std.error, p.value)
}

table_cutoff <- map_df(cutoffs, run_event_model) %>%
  mutate(
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE ~ ""
    ),
    cutoff = as.factor(cutoff),         # Für ordentliche Achsenbeschriftung
    event_time = as.factor(event_time)  # Für Gruppierung in geom_col
  )
print(table_cutoff)


plot_cutoff <- ggplot(table_cutoff, aes(x = cutoff, y = estimate, fill = event_time)) +
  geom_col(position = "dodge") +
  geom_errorbar(
    aes(ymin = estimate - 1.96 * std.error, ymax = estimate + 1.96 * std.error),
    position = position_dodge(width = 0.9),
    width = 0.2
  ) +
  geom_text(
    aes(label = signif),
    position = position_dodge(width = 0.9),
    vjust = -0.5,
    size = 5
  ) +
  labs(
    title = "Effect of Poppy Ban by Cutoff Threshold",
    x = "Cutoff Value (number of poppy ha in 2022)",
    y = "Estimated Effect on log(NTL + 1)",
    fill = "Years after\nban (event time)"
  ) +
  theme_minimal(base_family = "sans") +
  theme(
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA)
  )


## die ergebnisse zeigen die beste signifikanz bei einem cutoff von 170

# Plot speichern für PowerPoint
ggsave(
  filename = "event_study_cutoff_comparison.png",
  plot = plot_cutoff,
  path = here("output", "ev_st_poppy_ban"),
  width = 8,
  height = 5,
  dpi = 300
)

