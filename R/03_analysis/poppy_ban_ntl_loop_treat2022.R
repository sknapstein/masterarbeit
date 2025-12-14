library(fixest)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(here)
library(broom)


ntl_poppy <- readRDS(here("output", "cache", "ntl_poppy.rds"))
ntl_poppy_arable <- readRDS(here("output", "cache", "ntl_poppy_arable.rds"))


#EDIT: Ich hatte zuerst absolute Cutoffs erstellt. Dann aber hier die Reihenfolge geändert, weil ich mit relativen Angaben arbeiten will.

#1 Relative Cutoffs

#2 Absolute Cutoffs


######
#1 RELATVIE HA
#####

rel_cutoffs <- c(0, 0.1, 0.16)

rel_cut_model_22 <- function(rel_cutoff) {
  
  ntl_poppy_ban_data <- ntl_poppy_arable %>%
    mutate(
      dummy_poppy = ifelse(`2021_per_arable_ha` > rel_cutoff, 1, 0)   # <- hier rel_cutoff
    ) %>%
    select(GID_1, GID_2, dummy_poppy, starts_with("NTL_")) %>%
    pivot_longer(
      cols = starts_with("NTL_"),
      names_to = "year",
      names_pattern = "NTL_(\\d{4})_avg_masked_mean",
      values_to = "ntl"
    ) %>%
    mutate(
      year = as.integer(year),
      event_time = year - 2022,  # treatment year ist 2022
      ln_ntl = log(ntl + 1)
    ) %>%
    filter(year %in% 2019:2024)
  
  model <- feols(
    ln_ntl ~ i(event_time, dummy_poppy, ref = -1) | GID_2 + year, 
    data = ntl_poppy_ban_data,
    cluster = ~GID_1
  )
  
  tidy(model) %>%
    filter(grepl("^event_time::", term)) %>%  # nur Event-Times
    mutate(
      cutoff     = rel_cutoff,  # hier den einzelnen Wert anhängen
      event_time = as.integer(sub("event_time::(-?\\d+):dummy_poppy", "\\1", term))
    ) %>%
    select(cutoff, event_time, estimate, std.error, p.value)
}



table_rel_cutoff <- map_df(rel_cutoffs, rel_cut_model_22) %>%
  mutate(
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE ~ ""
    ),
    cutoff = as.factor(cutoff),        # Für ordentliche Achsenbeschriftung
    ## EDIT ich check das nicht ganz aber so klappt es 
    event_time = as.factor(event_time)  # Für Gruppierung in geom_col
  )

print(table_rel_cutoff)


plot_r_cutoff <- ggplot(table_rel_cutoff, aes(x = factor(cutoff), y = estimate, color = factor(event_time))) +
  geom_point(position = position_dodge(width = 0.6), size = 3) +
  geom_errorbar(
    aes(ymin = estimate - 1.96 * std.error, ymax = estimate + 1.96 * std.error),
    position = position_dodge(width = 0.6),
    width = 0.2, 
    show.legend = FALSE
  ) +
  geom_text(
    aes(label = signif),
    position = position_dodge(width = 0.6),
    vjust = -2,
    size = 4,
    show.legend = FALSE
  ) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  labs(
    title = "Effect of Poppy Ban by cutoff threshold of relative cultivation",
    x = "Cutoff Value for relative poppy cultivation area, 2021",
    y = "Estimated Effect on log(NTL + 1)"
  ) +
  scale_color_discrete(name = "t-2022") +
  theme_minimal(base_family = "sans") +
  theme(
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA)
  )


# Plot speichern für PowerPoint
ggsave(
  filename = "poppy_ban_2022_rel_cutoff_comparison.png",
  plot = plot_r_cutoff,
  path = here("output", "poppy_ban"),
  width = 8,
  height = 5,
  dpi = 300
)






######
#2 ABSOLUTE HA
#####

# Schwellenwerte für das Dummy-Kriterium
cutoffs <- c(0, 50, 170, 500, 1000)


run_event_model <- function(cutoff) {
  ntl_poppy_ban_data <- ntl_poppy %>%
    mutate(dummy_poppy = ifelse(`2021` > cutoff, 1, 0)) %>%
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
      event_time = year - 2022, #treatment year ist 2022
      ln_ntl = log(ntl + 1)
    ) %>%
    filter(year %in% 2019:2024)
  
  model <- feols(
    ln_ntl ~ i(event_time, dummy_poppy, ref = -1) | GID_2 + year, #referenzjahr ist 2021 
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


plot_cutoff <- ggplot(table_cutoff, aes(x = factor(cutoff), y = estimate, color = factor(event_time))) +
  geom_point(position = position_dodge(width = 0.6), size = 3) +
  geom_errorbar(
    aes(ymin = estimate - 1.96 * std.error, ymax = estimate + 1.96 * std.error),
    position = position_dodge(width = 0.6),
    width = 0.2, 
    show.legend = FALSE
  ) +
  geom_text(
    aes(label = signif),
    position = position_dodge(width = 0.6),
    vjust = -2,
    size = 4,
    show.legend = FALSE
  ) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  labs(
    title = "Effect of Poppy Ban by Cutoff Threshold",
    x = "Cutoff Value (number of poppy ha in 2021)",
    y = "Estimated Effect on log(NTL + 1)"
    ) +
   scale_color_discrete(name = "t-2022") +
 theme_minimal(base_family = "sans") +
  theme(
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA)
  )


## die ergebnisse zeigen die beste signifikanz bei einem cutoff von 170

# Plot speichern für PowerPoint
ggsave(
  filename = "poppy_ban_2022_cutoff_comparison.png",
  plot = plot_cutoff,
  path = here("output", "poppy_ban"),
  width = 8,
  height = 5,
  dpi = 300
)



########
# NUR FÜR CUTOFF 0
########

# Schwellenwerte für das Dummy-Kriterium
cutoffs <- c(0)

run_event_model <- function(cutoff) {
  ntl_poppy_ban_data <- ntl_poppy %>%
    mutate(dummy_poppy = ifelse(`2021` > cutoff, 1, 0)) %>%
    select(GID_1, GID_2, dummy_poppy, starts_with("NTL_")) %>%
    pivot_longer(
      cols = starts_with("NTL_"),
      names_to = "year",
      names_pattern = "NTL_(\\d{4})_avg_masked_mean",
      values_to = "ntl"
    ) %>%
    mutate(
      year = as.integer(year),
      event_time = year - 2022,     # Treatment Jahr = 2022
      ln_ntl = log(ntl + 1)
    ) %>%
    filter(year %in% 2019:2024)
  
  model <- feols(
    ln_ntl ~ i(event_time, dummy_poppy, ref = -1) | GID_2 + year,
    data = ntl_poppy_ban_data,
    cluster = ~GID_1
  )
  
  tidy(model) %>%
    filter(grepl("^event_time::", term)) %>%
    mutate(
      cutoff     = cutoff,
      event_time = as.integer(sub("event_time::(-?\\d+):dummy_poppy", "\\1", term))
    ) %>%
    select(cutoff, event_time, estimate, std.error, p.value)
}

# ---------- Tabelle erstellen ----------
table_cutoff <- map_df(cutoffs, run_event_model) %>%
  mutate(
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE            ~ ""
    ),
    # WICHTIG: event_time bleibt NUMERISCH!
    estimate  = ifelse(event_time == -1, NA, estimate),
    std.error = ifelse(event_time == -1, NA, std.error),
    signif    = ifelse(event_time == -1, "", signif)
  )

print(table_cutoff)

# ---------- Plot ----------
plot_cutoff_single <- ggplot(
  table_cutoff,
  aes(x = event_time, y = estimate)
) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dotted") +
  geom_point(size = 3, na.rm = TRUE) +
  geom_errorbar(
    aes(ymin = estimate - 1.96 * std.error,
        ymax = estimate + 1.96 * std.error),
    width = 0.2,
    na.rm = TRUE
  ) +
  geom_text(aes(label = signif), vjust = -2, size = 4, na.rm = TRUE) +
  geom_vline(xintercept = 0, linetype = "dotted") +
  scale_x_continuous(breaks = sort(unique(table_cutoff$event_time))) +
  labs(
    x = "t − 2022",
    y = "Estimated Effect on ln(NTL + 1)"
  ) +
  theme_minimal()

plot_cutoff_single

# ---------- Speichern ----------
ggsave(
  filename = "poppy_ban_2022_co0.png",
  plot = plot_cutoff_single,
  path = here("output", "poppy_ban"),
  width = 8,
  height = 5,
  dpi = 300
)
