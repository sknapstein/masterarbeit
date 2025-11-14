library(ggplot2)
library(here)
library(dplyr)
library(ggpattern)
library(sf)
library(tidyr)

ntl_year_tali <- readRDS(here("output", "cache", "ntl_tali.rds"))


ntl_year_tali <- ntl_year_tali %>%
  mutate(
    tali_cont_bin = case_when(
      tali_value  == 1 ~ 1,
      TRUE ~ 0
    )
  )


####
# Erstmal YEARLY
####


# --- 1. Daten vorbereiten ---
ntl_year_tali_long <- ntl_year_tali %>%
  select(GID_2, GID_1, tali_cont_bin, starts_with("NTL_")) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = "year",
    names_pattern = "NTL_(\\d{4})_avg_masked_mean",
    values_to = "ntl"
  ) %>%
  mutate(
    year   = as.integer(year),
    ln_ntl = log(ntl + 1)
  )

# --- 2. Durchschnittswerte berechnen ---
ntl_year_tali_summary <- ntl_year_tali_long %>%
  group_by(year, tali_cont_bin) %>%
  summarise(mean_ln_ntl = mean(ln_ntl, na.rm = TRUE), .groups = "drop")

# --- 3. Zeitreihenplot ---
plot_tali_ntl_trend <- ggplot(ntl_year_tali_summary, aes(x = year, y = mean_ln_ntl, color = factor(tali_cont_bin))) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2021, linetype = "dashed", color = "black") +
  labs(
    title = "Average log(NTL + 1) by Taliban Control",
    subtitle = "Districts with vs. without Taliban control",
    x = "Year",
    y = "Mean log(NTL + 1)",
    color = "Taliban Control"
  ) +
  theme_minimal(base_size = 13)

# --- 4. Plot anzeigen und speichern ---
plot_tali_ntl_trend
ggsave(here("output", "tali", "tali_ntl_yearly_trend.png"), plot_tali_ntl_trend, width = 7, height = 5)


# --- 5. Histogramm ---
histogram_tali_y <- ggplot(ntl_year_tali_long, aes(x = ln_ntl, fill = factor(tali_cont_bin))) +
  geom_histogram(bins = 30, alpha = 0.8, position = "dodge") +
  labs(
    title = "Distribution of yearly log(NTL + 1)",
    subtitle = "Districts with vs. without Taliban control",
    x = "log(NTL + 1)",
    y = "Number of Districts",
    fill = "Taliban Control"
  ) +
  theme_minimal(base_size = 13)

ggsave(here("output", "tali", "tali_ntl_yearly_histogram.png"), histogram_tali_y, width = 7, height = 5)



####
# QUARTERLY
####

ntl_quart_tali <- readRDS(here("output", "cache", "ntl_quart_tali.rds"))


# ---- 1. Daten vorbereiten ----
ntl_quart_tali_long <- ntl_quart_tali %>%
  select(NAME_2, tali_cont_bin_1, starts_with("NTL_")) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = c("year", "quarter"),
    names_pattern = "NTL_(\\d{4})Q(\\d)",
    values_to = "ntl"
  ) %>%
  mutate(
    year = as.integer(year),
    quarter = as.integer(quarter),
    ln_ntl = log(ntl + 1),
    time_index = year + (quarter - 1) / 4
  )

# ---- 2. Durchschnittswerte berechnen ----
ntl_quart_tali_summary <- ntl_quart_tali_long %>%
  group_by(time_index, year, quarter, tali_cont_bin_1) %>%
  summarise(mean_ln_ntl = mean(ln_ntl, na.rm = TRUE), .groups = "drop")

# ---- 3. Plot Zeitreihe ----
plot_tali_ntl_quarter <- ggplot(ntl_quart_tali_summary, aes(x = time_index, y = mean_ln_ntl, color = factor(tali_cont_bin_1))) +
  geom_line(size = 1.1) +
  geom_point(size = 1.8) +
  geom_vline(xintercept = 2021.75, linetype = "dashed", color = "black") +
  labs(
    title = "Average quarterly log(NTL + 1) by Taliban control",
    x = "Quarter",
    y = "Mean log(NTL + 1)",
    color = "Taliban control"
  ) +
  theme_minimal(base_size = 13)

plot_tali_ntl_quarter
ggsave(here("output", "tali", "tali_ntl_quart_avg_trend.png"), plot_tali_ntl_quarter, width = 8, height = 5)

# ---- 4. Histogramm ----
histogram_tali_q <- ggplot(ntl_quart_tali_long, aes(x = ln_ntl, fill = factor(tali_cont_bin_1))) +
  geom_histogram(bins = 40, alpha = 0.6, position = "dodge") +
  labs(
    title = "Distribution of quarterly log(NTL + 1)",
    x = "log(NTL + 1)",
    y = "Number of Districts",
    fill = "Taliban control"
  ) +
  theme_minimal(base_size = 13)

histogram_tali_q
ggsave(here("output", "tali", "tali_ntl_quart_avg_histogram.png"), histogram_tali_q, width = 7, height = 5)



##### ICH WILL ÜBERPRÜFEN WAS MIT DEN QUARTALSDATEN LOS IST
## zb sind die tali = 1 daten heller, was nicht sein kann



table(ntl_quart_tali$tali_cont_bin_1, useNA = "ifany")

names_tali_1_quarterly <- ntl_quart_tali %>%
  filter(tali_cont_bin_1 == 1) %>%
  distinct(NAME_2) %>%
  pull(NAME_2) %>%
  sort()

names_tali_1_yearly <- ntl_year_tali %>%
  filter(tali_cont_bin == 1) %>%
  distinct(NAME_2) %>%
  pull(NAME_2) %>%
  sort()

# 1. Vergleiche der Namensmengen
only_in_quarterly <- setdiff(names_tali_1_quarterly, names_tali_1_yearly)
only_in_yearly    <- setdiff(names_tali_1_yearly, names_tali_1_quarterly)
in_both           <- intersect(names_tali_1_quarterly, names_tali_1_yearly)

# 2. Ausgabe in der Konsole
cat("👉 Nur in QUARTERLY (nicht in YEARLY):\n", paste(only_in_quarterly, collapse = ", "), "\n\n")
cat("👉 Nur in YEARLY (nicht in QUARTERLY):\n", paste(only_in_yearly, collapse = ", "), "\n\n")
cat("👉 In beiden Datensätzen:\n", paste(in_both, collapse = ", "), "\n")

# Anzahl der Distrikte in beiden Gruppen
n_quarterly <- length(names_tali_1_quarterly)
n_yearly    <- length(names_tali_1_yearly)
n_both      <- length(in_both)
n_only_quarterly <- length(only_in_quarterly)
n_only_yearly    <- length(only_in_yearly)


cat("In beiden Datensätzen:        ", n_both, " (",
    round(100 * n_both / n_yearly, 1), "% der Yearly-Gruppe)\n")
