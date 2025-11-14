
library(dplyr)
library(tidyr)
library(ggplot2)
library(fixest)
library(broom)
library(purrr)
library(stringr)
library(here)

ntl_quart_poppy <- readRDS(here("output", "cache", "ntl_quart_poppy.rds"))

# Cutoff festlegen
cutoff_val <- 0

# Daten vorbereiten
ntl_quart_event <- ntl_quart_poppy %>%
  mutate(dummy_poppy = ifelse(`2021` > cutoff_val, 1, 0)) %>%
  select(GID_1, GID_2, dummy_poppy, starts_with("NTL_")) %>%
  pivot_longer(
    cols         = starts_with("NTL_"),
    names_to     = c("year", "quarter"),
    names_pattern = "^NTL_(\\d{4})Q(\\d)$",
    values_to    = "ntl"
  ) %>%
  mutate(
    year       = as.integer(year),
    quarter    = as.integer(quarter),
    time_id    = paste0(year, "Q", quarter),                      # Zeit-FE
    event_time = (year - 2022) * 4 + (quarter - 2),               # Quartale relativ zu 2022Q2
    ln_ntl     = log(ntl + 1)
  ) %>%
  filter(event_time >= -8, event_time <= 8)

# Modell schätzen
model_event <- feols(
  ln_ntl ~ i(event_time, dummy_poppy, ref = -1) | GID_2 + time_id,
  data    = ntl_quart_event,
  cluster = ~GID_1
)

# Ergebnisse aufbereiten
event_table <- tidy(model_event) %>%
  filter(grepl("^event_time::", term)) %>%
  mutate(
    event_time = as.integer(sub("event_time::(-?\\d+):dummy_poppy", "\\1", term)),
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE ~ ""
    ),
    quarter = factor((event_time + 1) %% 4 + 1, levels = 1:4, labels = c("Q1", "Q2", "Q3", "Q4"))
  )

print(event_table)

# Plot erstellen
pd <- position_dodge(width = 0.6)

plot_event <- ggplot(
  event_table, 
  aes(x = event_time, y = estimate, color = quarter)
  )+
  geom_point(position = pd, size = 3) +
  geom_errorbar(
    aes(ymin = estimate - 1.96 * std.error, ymax = estimate + 1.96 * std.error),
    position = pd,
    width = 0.2,
    show.legend = FALSE
  ) +
  geom_text(aes(label = signif), 
            vjust = -2, 
            size = 4,
            show.legend = FALSE
            ) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  
  scale_color_brewer(palette = "Set1", name = "Quarter") + 
   labs(
    title = "Effect of Poppy Ban on Poppy cultivating districts ( >0 ha in 2021)",
    subtitle = "FE: District, Quarter (time unit); Clustered SE at Province level",
    x = "Quarters relative to Q2 2022",
    y = "Estimated effect on log(NTL + 1)"
  ) +
  theme_minimal(base_family = "sans")

plot_event

# Plot speichern
ggsave(
  filename = "poppy_ban_ntl_quart_avg_EvSt_2022Q2_co0.png",
  plot     = plot_event,
  path     = here("output", "poppy_ban"),
  width    = 8,
  height   = 5,
  dpi      = 300
)

# jetzt noch für RELATIVE AREA


# Cutoff festlegen
rel_cutoff_val <- 0.16

ntl_poppy_arable <- readRDS(here("output", "cache", "ntl_poppy_arable.rds"))

ntl_quart_poppy <- ntl_quart_poppy %>%
  left_join(
    ntl_poppy_arable %>%
      select(GID_2, 
             `2020_per_arable_ha`, 
             `2021_per_arable_ha`, 
             `2022_per_arable_ha`),
    by = "GID_2"
  )

ntl_quart_event_relative <- ntl_quart_poppy %>%
  mutate(dummy_rel_poppy = ifelse(`2021_per_arable_ha` > rel_cutoff_val, 1, 0)) %>%
  select(GID_1, GID_2, dummy_rel_poppy, starts_with("NTL_")) %>%
  pivot_longer(
    cols         = starts_with("NTL_"),
    names_to     = c("year", "quarter"),
    names_pattern = "^NTL_(\\d{4})Q(\\d)$",
    values_to    = "ntl"
  ) %>%
  mutate(
    year       = as.integer(year),
    quarter    = as.integer(quarter),
    time_id    = paste0(year, "Q", quarter),                      # Zeit-FE
    event_time = (year - 2022) * 4 + (quarter - 2),               # Quartale relativ zu 2022Q2
    ln_ntl     = log(ntl + 1)
  ) %>%
  filter(event_time >= -8, event_time <= 8)



# Modell schätzen
model_relative <- feols(
  ln_ntl ~ i(event_time, dummy_rel_poppy, ref = -1) | GID_2 + time_id,
  data    = ntl_quart_event_relative,
  cluster = ~GID_1
)


# Ergebnisse aufbereiten
event_relative <- tidy(model_relative) %>%
  filter(grepl("^event_time::", term)) %>%
  mutate(
    event_time = as.integer(sub("event_time::(-?\\d+):dummy_rel_poppy", "\\1", term)),
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE ~ ""
    ),
    quarter = factor((event_time + 1) %% 4 + 1, levels = 1:4, labels = c("Q1", "Q2", "Q3", "Q4"))
  )

print(event_relative)


# Plot erstellen
pd <- position_dodge(width = 0.6)

plot_event <- ggplot(
  event_relative, 
  aes(x = event_time, y = estimate, color = quarter)
)+
  geom_point(position = pd, size = 3) +
  geom_errorbar(
    aes(ymin = estimate - 1.96 * std.error, ymax = estimate + 1.96 * std.error),
    position = pd,
    width = 0.2,
    show.legend = FALSE
  ) +
  geom_text(aes(label = signif), 
            vjust = -2, 
            size = 4,
            show.legend = FALSE
  ) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  
  scale_color_brewer(palette = "Set1", name = "Quarter") + 
  labs(
    title = "Effect of Poppy Ban on Poppy cultivating districts ( >16% relative cultivation area, 2021)",
    x = "Quarters relative to Q2 2022",
    y = "Estimated effect on log(NTL + 1)"
  ) +
  theme_minimal(base_family = "sans")

plot_event

# Plot speichern
ggsave(
  filename = "poppy_ban_ntl_quart_avg_EvSt_2022Q2_rel_co16.png",
  plot     = plot_event,
  path     = here("output", "poppy_ban"),
  width    = 8,
  height   = 5,
  dpi      = 300
)




##### jetzt für alternatives treatment timing 2023

#zuerst relative diesmal


ntl_quart_event_relative <- ntl_quart_poppy %>%
  mutate(dummy_rel_poppy = ifelse(`2022_per_arable_ha` > rel_cutoff_val, 1, 0)) %>%
  select(GID_1, GID_2, dummy_rel_poppy, starts_with("NTL_")) %>%
  pivot_longer(
    cols         = starts_with("NTL_"),
    names_to     = c("year", "quarter"),
    names_pattern = "^NTL_(\\d{4})Q(\\d)$",
    values_to    = "ntl"
  ) %>%
  mutate(
    year       = as.integer(year),
    quarter    = as.integer(quarter),
    time_id    = paste0(year, "Q", quarter),                      # Zeit-FE
    event_time = (year - 2023) * 4 + (quarter - 2),               # Quartale relativ zu 2022Q2
    ln_ntl     = log(ntl + 1)
  ) %>%
  filter(event_time >= -8, event_time <= 8)



# Modell schätzen
model_relative <- feols(
  ln_ntl ~ i(event_time, dummy_rel_poppy, ref = -1) | GID_2 + time_id,
  data    = ntl_quart_event_relative,
  cluster = ~GID_1
)


# Ergebnisse aufbereiten
event_relative <- tidy(model_relative) %>%
  filter(grepl("^event_time::", term)) %>%
  mutate(
    event_time = as.integer(sub("event_time::(-?\\d+):dummy_rel_poppy", "\\1", term)),
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE ~ ""
    ),
    quarter = factor((event_time + 1) %% 4 + 1, levels = 1:4, labels = c("Q1", "Q2", "Q3", "Q4"))
  )

print(event_relative)


# Plot erstellen
pd <- position_dodge(width = 0.6)

plot_event <- ggplot(
  event_relative, 
  aes(x = event_time, y = estimate, color = quarter)
)+
  geom_point(position = pd, size = 3) +
  geom_errorbar(
    aes(ymin = estimate - 1.96 * std.error, ymax = estimate + 1.96 * std.error),
    position = pd,
    width = 0.2,
    show.legend = FALSE
  ) +
  geom_text(aes(label = signif), 
            vjust = -2, 
            size = 4,
            show.legend = FALSE
  ) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  
  scale_color_brewer(palette = "Set1", name = "Quarter") + 
  labs(
    title = "Effect of Poppy Ban on Poppy cultivating districts ( >16% relative cultivation area, 2022)",
    x = "Quarters relative to Q2 2023",
    y = "Estimated effect on log(NTL + 1)"
  ) +
  theme_minimal(base_family = "sans")

plot_event

# Plot speichern
ggsave(
  filename = "poppy_ban_ntl_quart_avg_EvSt_2023Q2_rel_co16.png",
  plot     = plot_event,
  path     = here("output", "poppy_ban"),
  width    = 8,
  height   = 5,
  dpi      = 300
)

#jetzt ABSOLUT

# Cutoff festlegen
cutoff_val <- 0

# Daten vorbereiten
ntl_quart_event_2023 <- ntl_quart_poppy %>%
  mutate(dummy_poppy = ifelse(`2022` > cutoff_val, 1, 0)) %>%
  select(GID_1, GID_2, dummy_poppy, starts_with("NTL_")) %>%
  pivot_longer(
    cols         = starts_with("NTL_"),
    names_to     = c("year", "quarter"),
    names_pattern = "^NTL_(\\d{4})Q(\\d)$",
    values_to    = "ntl"
  ) %>%
  mutate(
    year       = as.integer(year),
    quarter    = as.integer(quarter),
    time_id    = paste0(year, "Q", quarter),                      # Zeit-FE
    event_time = (year - 2023) * 4 + (quarter - 2),               # Quartale relativ zu 2023Q2
    ln_ntl     = log(ntl + 1)
  ) %>%
  filter(event_time >= -8, event_time <= 8)

# Modell schätzen
model_event <- feols(
  ln_ntl ~ i(event_time, dummy_poppy, ref = -1) | GID_2 + time_id,
  data    = ntl_quart_event_2023,
  cluster = ~GID_1
)

# Ergebnisse aufbereiten
event_table_23 <- tidy(model_event) %>%
  filter(grepl("^event_time::", term)) %>%
  mutate(
    event_time = as.integer(sub("event_time::(-?\\d+):dummy_poppy", "\\1", term)),
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE ~ ""
    ),
    quarter = factor((event_time + 1) %% 4 + 1, levels = 1:4, labels = c("Q1", "Q2", "Q3", "Q4"))
  )

print(event_table_23)

# Plot erstellen
pd <- position_dodge(width = 0.6)

plot_event_23 <- ggplot(
  event_table_23, 
  aes(x = event_time, y = estimate, color = quarter)
)+
  geom_point(position = pd, size = 3) +
  geom_errorbar(
    aes(ymin = estimate - 1.96 * std.error, ymax = estimate + 1.96 * std.error),
    position = pd,
    width = 0.2,
    show.legend = FALSE
  ) +
  geom_text(aes(label = signif), 
            vjust = -2, 
            size = 4,
            show.legend = FALSE
  ) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_color_brewer(palette = "Set1", name = "Quarter") + 
  labs(
    title = "Effect of Poppy Ban on Poppy cultivating districts ( >0 ha in 2022)",
    subtitle = "FE: District, Quarter (time unit); Clustered SE at Province level",
    x = "Quarters relative to Q2 2023",
    y = "Estimated effect on log(NTL + 1)"
  ) +
  theme_minimal(base_family = "sans")

plot_event_23

# Plot speichern
ggsave(
  filename = "poppy_ban_ntl_quart_avg_EvSt_2023Q2_co0.png",
  plot     = plot_event_23,
  path     = here("output", "poppy_ban"),
  width    = 8,
  height   = 5,
  dpi      = 300
)

#achtung, hier gibt es nur 6 perioden nach treatment, weil ich nur die quartale bis 2024Q4 eingespeist hab



# nochmal mit 170 cutoff zum vergleich

# Cutoff festlegen
cutoff_val <- 170

# Daten vorbereiten
ntl_quart_event_2023 <- ntl_quart_poppy %>%
  mutate(dummy_poppy = ifelse(`2022` > cutoff_val, 1, 0)) %>%
  select(GID_1, GID_2, dummy_poppy, starts_with("NTL_")) %>%
  pivot_longer(
    cols         = starts_with("NTL_"),
    names_to     = c("year", "quarter"),
    names_pattern = "^NTL_(\\d{4})Q(\\d)$",
    values_to    = "ntl"
  ) %>%
  mutate(
    year       = as.integer(year),
    quarter    = as.integer(quarter),
    time_id    = paste0(year, "Q", quarter),                      # Zeit-FE
    event_time = (year - 2023) * 4 + (quarter - 2),               # Quartale relativ zu 2022Q2
    ln_ntl     = log(ntl + 1)
  ) %>%
  filter(event_time >= -8, event_time <= 8)

# Modell schätzen
model_event <- feols(
  ln_ntl ~ i(event_time, dummy_poppy, ref = -1) | GID_2 + time_id,
  data    = ntl_quart_event_2023,
  cluster = ~GID_1
)

# Ergebnisse aufbereiten
event_table_2023 <- tidy(model_event) %>%
  filter(grepl("^event_time::", term)) %>%
  mutate(
    event_time = as.integer(sub("event_time::(-?\\d+):dummy_poppy", "\\1", term)),
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE ~ ""
    )
  )

print(event_table_2023)

# Plot erstellen
plot_event <- ggplot(event_table_2023, aes(x = event_time, y = estimate)) +
  geom_col(fill = "steelblue") +
  geom_errorbar(
    aes(ymin = estimate - 1.96 * std.error, ymax = estimate + 1.96 * std.error),
    width = 0.2
  ) +
  geom_text(aes(label = signif), vjust = -0.5, size = 5) +
  geom_vline(xintercept = -0.5, linetype = "dashed", color = "red") +
  labs(
    title = "Event Study: Poppy Ban (Cutoff = 170 ha in 2022)",
    x = "Event Time (quarters, ref = 2023 Q1)",
    y = "Estimated effect on log(NTL + 1)"
  ) +
  theme_minimal(base_family = "sans") +
  theme(
    panel.background  = element_rect(fill = "white", colour = NA),
    plot.background   = element_rect(fill = "white", colour = NA),
    legend.background = element_rect(fill = "white", colour = NA)
  )

# Plot speichern
ggsave(
  filename = "poppy_ban_ntl_quart_EvSt_2023Q2_co170.png",
  plot     = plot_event,
  path     = here("output", "poppy_ban"),
  width    = 8,
  height   = 5,
  dpi      = 300
)


###VIELLEICHT MAL VERSCHIEDENE ZEITPUNKTE AUSPROBIERN (PLACEBO TESTS) UM ZU GUCKEN WANN EIN EFFEKT AUFTRITT






##### loop für verschiedene cultivation area cutoffs


# Schwellenwerte für das Dummy-Kriterium
cutoffs <- c(0, 50, 170, 500, 1000)

# Hilfsfunktion: aus NTL_YYYYQ# Jahr/Quartal parsen
# Event-Time in QUARTALEN relativ zu 2022 Q2:
# event_time = (year - 2022)*4 + (quarter - 2)
event_time_from_yq <- function(year, quarter) {
  (year - 2023) * 4 + (quarter - 2)
}

run_event_model_quarter <- function(cutoff) {
  # Breites -> langes Format, Quartale extrahieren
  ntl_poppy_quarter_data <- ntl_quart_poppy %>%
    mutate(dummy_poppy = ifelse(`2021` > cutoff, 1, 0)) %>%
    select(GID_1, GID_2, dummy_poppy, starts_with("NTL_")) %>%
    pivot_longer(
      cols       = starts_with("NTL_"),
      names_to   = c("year", "quarter"),
      names_pattern = "^NTL_(\\d{4})Q(\\d)$",
      values_to  = "ntl"
    ) %>%
    mutate(
      year        = as.integer(year),
      quarter     = as.integer(quarter),
      time_id     = paste0(year, "Q", quarter),                 # Zeit-FE
      event_time  = event_time_from_yq(year, quarter),
      ln_ntl      = log(ntl + 1)
    ) %>%
    # Beschränke Analysefenster (wie zuvor, aber quartalsgenau)
    filter(event_time >= -12, event_time <= 12)
  
  
  # Zwei-Wege-FE: Distrikt (GID_2) & quartalsspezifische Zeit-FE
  model <- feols(
    ln_ntl ~ i(event_time, dummy_poppy, ref = -1) | GID_2 + time_id,
    data    = ntl_poppy_quarter_data,
    cluster = ~ GID_1
  )
  
  tidy(model) %>%
    filter(grepl("^event_time::", term)) %>%
    mutate(
      cutoff     = cutoff,
      event_time = as.integer(sub("event_time::(-?\\d+):dummy_poppy", "\\1", term))
    ) %>%
    select(cutoff, event_time, estimate, std.error, p.value)
}

# Modelle für alle Cutoffs laufen lassen
table_cutoff_q <- map_df(cutoffs, run_event_model_quarter) %>%
  mutate(
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE ~ ""
    ),
    cutoff     = factor(cutoff, levels = cutoffs),
    event_time = factor(event_time)  # für gruppierte Balken
  )

print(table_cutoff_q)

# Plot
plot_cutoff_q <- ggplot(table_cutoff_q, aes(x = cutoff, y = estimate, fill = event_time)) +
  geom_col(position = position_dodge(width = 0.9)) +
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
    title = "Effect of Poppy Ban by Cutoff Threshold (Quarterly)",
    x = "Cutoff (poppy ha in 2021)",
    y = "Estimated effect on log(NTL + 1)",
    fill = "Event time (quarters)\nref = 2023 Q1"
  ) +
  theme_minimal(base_family = "sans") +
  theme(
    panel.background  = element_rect(fill = "white", color = NA),
    plot.background   = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA)
  )

# Speichern
ggsave(
  filename = "poppy_ban_ntl_quart_cutoff_compa_2023Q1.png",
  plot     = plot_cutoff_q,
  path     = here("output", "poppy_ban"),
  width    = 8,
  height   = 5,
  dpi      = 300
)
