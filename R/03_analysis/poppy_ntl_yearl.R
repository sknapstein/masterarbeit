library(fixest)
library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(broom)
library(readr)
library(here)

ntl_poppy <- readRDS(here("output", "cache", "ntl_poppy.rds"))

#1. mehrer absolute cutoffs
#2. mehrere relative cutoffs
#3. ein absoluter cutoff (0)

cutoffs <- c(10, 50, 170, 500, 1000)

# Zielordner sicherstellen
dir.create(here("output", "poppy"), showWarnings = FALSE, recursive = TRUE)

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
    ln_ntl ~ i(event_time, dummy_poppy, ref = -1) | GID_2 + year, #Referenzjahr muss 2020 (-1) sein, weil 2021 beeinflusst durchs treatment ist
    data = ntl_poppy_data,
    cluster = ~GID_1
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
write_csv(ev_st_poppy, here("output", "poppy", "event_study_all_cutoffs_ref2020.csv"))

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
  path = here("output", "poppy"),
  width = 8,
  height = 5,
  dpi = 300
)





#### 2. mit relativem cutoff (arable)

ntl_poppy_arable <- readRDS(here("output", "cache", "ntl_poppy_arable.rds"))

rel_cutoffs <- c(0, 0.01, 0.1, 0.16)

# Zielordner sicherstellen
dir.create(here("output", "poppy"), showWarnings = FALSE, recursive = TRUE)

# Ergebnisse für alle Cutoffs sammeln
ev_st_poppy <- map_df(rel_cutoffs, function(rcut) { #hier muss es function(rcut) heißen 
  ntl_poppy_arable_data <- ntl_poppy_arable %>%
    mutate(dummy_poppy = ifelse(`2020_per_arable_ha` > rcut, 1, 0)) %>%
    select(GID_2, GID_1, dummy_poppy, starts_with("NTL_")) %>%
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
  
  model_poppy_arable <- feols(
    ln_ntl ~ i(event_time, dummy_poppy, ref = -1) | GID_2 + year, #Referenzjahr muss 2020 (-1) sein, weil 2021 beeinflusst durchs treatment ist
    data = ntl_poppy_arable_data,
    cluster = ~GID_1
  )
  
  tidy(model_poppy_arable) %>%
    filter(grepl("event_time::", term)) %>%
    mutate(
      event_time = as.integer(gsub("event_time::(\\-?\\d+):dummy_poppy", "\\1", term)),
      rel_cutoffs = rcut,
      signif = case_when(
        p.value < 0.001 ~ "***",
        p.value < 0.01 ~ "**",
        p.value < 0.05 ~ "*",
        p.value < 0.1 ~ ".",
        TRUE ~ ""
      )
    ) %>%
    select(rel_cutoffs, event_time, estimate, std.error, p.value, signif)
})



# Tabelle speichern
write_csv(ev_st_poppy, here("output", "poppy", "event_study_rel_cutoffs_ref2020.csv"))

pd <- position_dodge(width = 0.6)

plot_all <- ggplot(ev_st_poppy, aes(x = factor(rel_cutoffs), y = estimate, color = factor(event_time))) +
  geom_point(position = pd, size = 3) +
  geom_errorbar(
    aes(ymin = estimate - 1.96 * std.error, ymax = estimate + 1.96 * std.error),
    position = pd, width = 0.2, show.legend = FALSE
  ) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  geom_text(
    aes(label = signif),
    position = pd,
    vjust = -2.0,   # Sternchen über dem Punkt
    size  = 4,
    show.legend = FALSE
  ) +
  labs(
    title = "Effect of poppy cultivation by different cutoff thresholds of relative cultivation",
    x = "Cutoff Value (ha of poppy cultivation divided by ha of irrigated land)",
    y = "Estimated Effect on log(NTL + 1)",
    color = "t-2021"
  ) +
  theme_minimal(base_family = "sans") +
  theme(
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA),
    legend.background= element_rect(fill = "white", color = NA)
  )


# Plot speichern
ggsave(
  filename = "event_study_rel_cutoff_comparison_ref2020.png",
  plot = plot_all,
  path = here("output", "poppy"),
  width = 8,
  height = 5,
  dpi = 300
)



#### 3.Das ganze nochmal für einen festgelegten Schwellenwert aufschreiben.


# === Cutoff hier festlegen ===
cutoff <- 0  # <-- anpassen

# Zielordner
dir.create(here("output", "poppy"), showWarnings = FALSE, recursive = TRUE)

# Daten aufbereiten
ntl_poppy_data <- ntl_poppy %>%
  mutate(dummy_poppy = ifelse(`2020` > cutoff, 1, 0)) %>%
  select(GID_2, GID_1, dummy_poppy, starts_with("NTL_")) %>%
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

# Event-Study (Referenz: 2020 -> event_time = -1)
model <- feols(
  ln_ntl ~ i(event_time, dummy_poppy, ref = -1) | GID_2 + year,
  data = ntl_poppy_data,
  cluster = ~ GID_1
)

ev_st_one <- tidy(model) %>%
  filter(grepl("event_time::", term)) %>%
  mutate(
    event_time = as.integer(gsub("event_time::(\\-?\\d+):dummy_poppy", "\\1", term)),
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE            ~ ""
    )
  ) %>%
  select(event_time, estimate, std.error, p.value, signif)

# Tabelle speichern
write_csv(
  ev_st_one,
  here("output", "poppy", paste0("event_study_cutoff_", cutoff, "_ref2020.csv"))
)

# Plot: eine Grafik für den gewählten Cutoff
plot_one <- ggplot(ev_st_one, aes(x = event_time, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dotted") +
  geom_point(size = 2.5) +
  geom_errorbar(aes(ymin = estimate - 1.96 * std.error,
                    ymax = estimate + 1.96 * std.error),
                width = 0.1) +
  geom_text(aes(label = signif), vjust = -0.8, size = 4) +
  scale_x_continuous(breaks = sort(unique(ev_st_one$event_time))) +
  labs(
    title = paste0("Effect of Poppy Cultivation (>0 ha)", cutoff, " ha)"),
    x = "t-2021",
    y = "Estimated Effect on log(NTL + 1)"
  ) +
  theme_minimal(base_family = "sans") +
  theme(
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    legend.position = "none"
  )

# Plot speichern
ggsave(
  filename = paste0("event_study_cutoff_", cutoff, "_ref2020.png"),
  plot = plot_one,
  path = here("output", "poppy"),
  width = 7,
  height = 4.5,
  dpi = 300
)

