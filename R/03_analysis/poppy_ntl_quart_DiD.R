library(dplyr)
library(tidyr)
library(here)
library(fixest)
library(broom)
library(readr)
library(ggplot2)

# Daten laden (Quarter-File)
ntl_quart_poppy <- readRDS(here("output", "cache", "ntl_quart_poppy.rds"))

# Treatment-Dummy basierend auf Poppy 2020 > 170 ha
ntl_quart_poppy <- ntl_quart_poppy %>%
  mutate(dummy_poppy_20 = ifelse(`2020` > 170, 1, 0))

# Long-Format für Quartals-NTL:
# NTL-Spalten heißen z.B. NTL_2018Q1, ..., NTL_2024Q4
ntl_q_long <- ntl_quart_poppy %>%
  select(GID_2, NAME_1, dummy_poppy_20, starts_with("NTL_")) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = c("year", "quarter"),
    names_pattern = "NTL_(\\d{4})Q(\\d)",
    values_to = "ntl"
  ) %>%
  mutate(
    year    = as.integer(year),
    quarter = as.integer(quarter),
    ln_ntl  = log(ntl + 1),
    treated = dummy_poppy_20,
    # Post = 1 ab 2021Q3 (Treatment ab August 2021)
    post = ifelse(year > 2021 | (year == 2021 & quarter >= 3), 1, 0),
    # Zeit-FE als Quarter-Faktor
    time_fe = factor(paste0(year, "Q", quarter)),
    # District-FE (nutze GID_2; falls du join_key hast, kannst du den nutzen)
    district_fe = factor(GID_2)
  ) %>%
  # Optional: Zeitraum begrenzen (hier bis 2024Q4, weil im Datensatz vorhanden)
  filter(year >= 2018, year <= 2024)

# --- DiD (TWFE) ---
did_q_model <- feols(
  ln_ntl ~ treated * post | district_fe + time_fe,
  data = ntl_q_long,
  cluster = ~ NAME_1  # Cluster auf Provinzebene
)

# Zusammenfassung (optional in der Console ansehen)
summary(did_q_model, cluster = ~ NAME_1)

# --- Ergebnisse speichern ---
dir.create(here("output", "poppy"), showWarnings = FALSE, recursive = TRUE)

did_q_results <- tidy(did_q_model, cluster = "NAME_1")
write_csv(did_q_results, here("output", "poppy", "poppy_ntl_quarterly_did_results_cutoff170.csv"))

# --- 2-Punkt-Grafik (Pre vs. Post) ---
# Pre = bis inkl. 2021Q2, Post = ab 2021Q3
plot_q_df <- ntl_q_long %>%
  mutate(period = ifelse(year < 2021 | (year == 2021 & quarter <= 2), "Pre (≤ 2021Q2)", "Post (≥ 2021Q3)")) %>%
  group_by(period, treated) %>%
  summarize(mean_ln_ntl = mean(ln_ntl, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    group = ifelse(treated == 1, "Treatment", "Control"),
    period = factor(period, levels = c("Pre (≤ 2021Q2)", "Post (≥ 2021Q3)"))
  )

p_did_q_simple <- ggplot(plot_q_df, aes(x = period, y = mean_ln_ntl, group = group, color = group)) +
  geom_point(size = 3) +
  geom_line(size = 1) +
  labs(
    title = "Difference-in-Differences (Quarterly): Treatment vs. Control",
    x = "",
    y = "Mean log(NTL + 1)",
    color = ""
  ) +
  theme_minimal(base_family = "sans")

ggsave(
  filename = "poppy_ntl_quart_DiD.png",
  plot = p_did_q_simple,
  path = here("output", "poppy"),
  width = 6,
  height = 4,
  dpi = 300
)












# --- Optional (empfohlen): Event-Study relativ zu 2021Q2 als Referenz ---
# Nur falls du gleich die Pre-Trends formal zeigen willst:
ntl_q_es <- ntl_q_long %>%
  mutate(
    # lineare Quarter-Zeit: 4*Jahr + Quartal, Referenz = 2021Q2
    tq = 4 * year + quarter,
    tq_ref = 4 * 2021 + 2,
    event_time = tq - tq_ref
  )

es_q_model <- feols(
  ln_ntl ~ i(event_time, treated, ref = 0) | district_fe + time_fe,
  data = ntl_q_es,
  cluster = ~ NAME_1
)

es_q_results <- tidy(es_q_model) %>%
  mutate(
    event_time = as.integer(gsub("event_time::(-?\\d+):treated", "\\1", term)),
    ci_low  = estimate - 1.96 * std.error,
    ci_high = estimate + 1.96 * std.error
  ) %>%
  arrange(event_time)

write_csv(es_q_results, here("output", "poppy", "poppy_ntl_quarterly_eventstudy_ref2021Q2.csv"))

es_q_plot <- ggplot(es_q_results, aes(x = event_time, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.15) +
  labs(
    title = "Event Study (Quarterly) — Reference: 2021Q2",
    x = "Quarters relative to 2021Q2",
    y = "Effect on log(NTL + 1)"
  ) +
  theme_minimal(base_family = "sans")

ggsave(
  filename = "event_study_quarterly_ref2021Q2.png",
  plot = es_q_plot,
  path = here("output", "poppy"),
  width = 7,
  height = 4.5,
  dpi = 300
)
