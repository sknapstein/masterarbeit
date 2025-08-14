library(fixest)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(here)

ntl_poppy <- readRDS(here("output", "cache", "ntl_poppy.rds"))


# Schwellenwerte für das Dummy-Kriterium
cutoffs <- c(0, 50, 170, 500, 1000)

library(broom)

run_event_model <- function(cutoff) {
  ntl_poppy_ban_data <- ntl_poppy %>%
    mutate(dummy_poppy = ifelse(`2022` > cutoff, 1, 0)) %>% #dummy wird dann auch erst in 2022 gemacht
    # 
    select(GID_1, GID_2, dummy_poppy, starts_with("NTL_"))%>%
    pivot_longer(
      cols = starts_with("NTL_"),
      names_to = "year",
      names_pattern = "NTL_(\\d{4})_avg_masked_mean",
      values_to = "ntl"
    ) %>%
    mutate(
      year = as.integer(year),
      event_time = year - 2023, #treatment year ist 2023
      ln_ntl = log(ntl + 1)
    ) %>%
    filter(year %in% 2020:2024)
  
  model <- feols(
    ln_ntl ~ i(event_time, dummy_poppy, ref = -1) | GID_2 + year, #referenzjahr ist 2022
    data = ntl_poppy_ban_data,
    cluster = ~GID_1
  )
  
  tidy_model <- tidy(model)
  
  tidy(model) %>%
    filter(grepl("^event_time::", term)) %>%  # nur Event-Times
    mutate(
      cutoff     = cutoff,
      event_time = as.integer(sub("event_time::(-?\\d+):dummy_poppy", "\\1", term))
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
    fill = "Years after effective \nban (event time = 2023)"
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
  filename = "poppy_ban_2023_cutoff_comparison.png",
  plot = plot_cutoff,
  path = here("output", "poppy_ban"),
  width = 8,
  height = 5,
  dpi = 300
)

