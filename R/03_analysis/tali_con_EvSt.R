library(dplyr)
library(tidyr)
library(fixest)
library(broom)
library(here)
library(readr)
library(ggplot2)


ntl_tali <- readRDS(here("output", "cache", "ntl_tali.rds"))

ntl_tali <- ntl_tali %>%
  mutate(
    tali_cont_bin_1 = case_when(
      tali_value == 1 ~ 1,
      TRUE ~ 0
    )
  )

# 1. Long Format vorbereiten
did_data_tali <- ntl_tali %>%
  select(GID_2, GID_1, tali_cont_bin_1,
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
    treat_year = if_else(tali_cont_bin_1 == 1, 2021L, NA_integer_),  # nur für behandelte Distrikte gesetzt
    rel_year = year - treat_year,  # wird bei Kontrollgruppe automatisch NA
    event_time = year - 2021
  )%>%
  filter(year %in% 2018:2024)

# 2. Event-Study: DiD über Zeit (Treatment vs. Control)
# Kontrollgruppen bleiben erhalten, rel_year ist dort NA → sauber
eventstudy_tali <- feols(
  ln_ntl ~ i(year, tali_cont_bin_1, ref = 2020) | GID_2 + year,
  data = did_data_tali,
  cluster = ~GID_1
)


ev_st_tali_y <- tidy(eventstudy_tali) %>%
  filter(grepl("^year::", term)) %>%   # <-- KORREKT
  mutate(
    event_time = as.integer(gsub("year::(\\d+):tali_cont_bin_1", "\\1", term)) - 2021,
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE ~ ""
    )
  ) %>%
  select(event_time, estimate, std.error, p.value, signif)

plot_tali_evst <- ggplot(ev_st_tali_y, aes(x = event_time, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dotted") +
  geom_point(size = 2.5) +
  geom_errorbar(
    aes(ymin = estimate - 1.96 * std.error,
        ymax = estimate + 1.96 * std.error),
    width = 0.1
  ) +
  geom_text(aes(label = signif), vjust = -1.6, size = 4) +
  scale_x_continuous(
    breaks = sort(unique(ev_st_tali_y$event_time))
  ) +
  labs(
    x = "t-2021",
    y = "Estimated Effect on ln(NTL + 1)"
  ) +
  theme_minimal(base_family = "sans") +
  theme(
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    legend.position = "none"
  )

plot_tali_evst

# Plot speichern
ggsave(
  filename = "event_study_tali_2021.png",
  plot = plot_tali_evst,
  path = here("output", "tali"),
  width = 7,
  height = 4.5,
  dpi = 300
)




#--------------------------------------------
#QUARTERLY
#--------------------------------------------



sf_ntl_quarterly <- readRDS(here("output", "cache", "sf_ntl_quarterly_avg.rds"))

library(sf)

ntl_quart_tali <- sf_ntl_quarterly %>%
  st_drop_geometry() %>%                     # Geometrie aus sf_ntl_quarterly raus
  left_join(
    ntl_tali %>%
      st_drop_geometry() %>%                 # Geometrie aus ntl_tali raus
      select(ID,tali_value, tali_cont_bin_1), # nur die beiden Variablen
    by = "ID"
  )

#wegen fehlermeldung folgender behilfscode
ntl_quart_tali <- left_join(
  as.data.frame(sf_ntl_quarterly)[, c("ID", "NAME_1","NAME_2", grep("^NTL_", names(sf_ntl_quarterly), value = TRUE))],
  as.data.frame(ntl_tali)[, c("ID", "tali_value", "tali_cont_bin_1")],
  by = "ID"
)

saveRDS(ntl_quart_tali, here("output", "cache", "ntl_quart_tali.rds"))

# 1. Long Format mit relativen Quartalen
ntl_quart_event_tali <- ntl_quart_tali %>%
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
    event_time = (year - 2021) * 4 + (quarter - 2),               # Q2 2021 ist Referenzzeitpunkt
    ln_ntl     = log(ntl + 1),
    district_fe = factor(ID),
  ) %>%
  filter(event_time >= -8, event_time <= 8)

# Modell schätzen (Referenz = Q2 2021 ⇒ event_time = -1)
model_event_tali <- feols(
  ln_ntl ~ i(event_time, tali_cont_bin_1, ref = -1) | district_fe + time_id,
  data    = ntl_quart_event_tali,
  cluster = ~NAME_1
)

#Ergebniss in Tabelle

event_table_tali <- tidy(model_event_tali) %>%
  filter(grepl("^event_time::", term)) %>%
  mutate(
    event_time = as.integer(sub("event_time::(-?\\d+):tali_cont_bin_1", "\\1", term)),
    estimate = estimate,
    conf.low = estimate - 1.96 * std.error,
    conf.high = estimate + 1.96 * std.error,
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE ~ ""
    ),
    quarter = factor((event_time + 2) %% 4 + 1, levels = 1:4, labels = c("Q1", "Q2", "Q3", "Q4"))
    )

print(event_table_tali)


plot_event_tali <- ggplot(
  event_table_tali, aes(x = event_time, y = estimate, color = quarter)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2) +
  scale_color_brewer(palette = "Set1", name = "Quarter") +
  geom_text(
    aes(label = signif),
    vjust = -2,          # Sternchen oberhalb der Punkte
    size = 4,
    show.legend = FALSE
  ) +
  labs(
    x = "Quarters relative to Q3 2021",
    y = "Estimated effect on log(NTL + 1)",
    caption = "*** p < 0.01, ** p < 0.05, * p < 0.1\nError bars show 95% confidence intervals."
  ) +
  theme_minimal(base_family = "sans")

ggsave(
  filename = "tali_ntl_quart_avg_EvSt_2021Q3.png",
  plot     = plot_event_tali,
  path     = here("output", "tali"),
  width    = 8,
  height   = 5,
  dpi      = 300
)

### mit andern FE abspeichern


model_event_tali <- feols(
  ln_ntl ~ i(event_time, tali_cont_bin_1, ref = -1) | 
    factor(quarter) + year + district_fe,
  data    = ntl_quart_event_tali,
  cluster = ~NAME_1
)


event_table_tali <- tidy(model_event_tali) %>%
  filter(grepl("^event_time::", term)) %>%
  mutate(
    event_time = as.integer(sub("event_time::(-?\\d+):tali_cont_bin_1", "\\1", term)),
    estimate = estimate,
    conf.low = estimate - 1.96 * std.error,
    conf.high = estimate + 1.96 * std.error,
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE ~ ""
    ),
    quarter = factor((event_time + 2) %% 4 + 1, levels = 1:4, labels = c("Q1", "Q2", "Q3", "Q4"))
  )

print(event_table_tali)


plot_event_tali <- ggplot(
  event_table_tali, aes(x = event_time, y = estimate, color = quarter)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2) +
  scale_color_brewer(palette = "Set1", name = "Quarter") +
  geom_text(
    aes(label = signif),
    vjust = -2,          # Sternchen oberhalb der Punkte
    size = 4,
    show.legend = FALSE
  ) +
  labs(
    x = "Quarters relative to Q3 2021",
    y = "Estimated effect on log(NTL + 1)",
    caption = "Notes: *** p < 0.001, ** p < 0.01, * p < 0.05, . p < 0.1.
Error bars show 95% confidence intervals.
Model includes district fixed effects, quarter fixed effects pooled across years, and year fixed effects.
Standard errors are clustered at the province level."
  ) +
  theme_minimal(base_family = "sans")

ggsave(
  filename = "tali_ntl_quart_avg_EvSt_2021Q3_FE_QuarterAndYear.png",
  plot     = plot_event_tali,
  path     = here("output", "tali"),
  width    = 8,
  height   = 5,
  dpi      = 300
)


### nochmal nur Quarter und District


model_event_tali <- feols(
  ln_ntl ~ i(event_time, tali_cont_bin_1, ref = -1)|
    factor(quarter) + district_fe,
  data    = ntl_quart_event_tali,
  cluster = ~NAME_1
)


event_table_tali <- tidy(model_event_tali) %>%
  filter(grepl("^event_time::", term)) %>%
  mutate(
    event_time = as.integer(sub("event_time::(-?\\d+):tali_cont_bin_1", "\\1", term)),
    estimate = estimate,
    conf.low = estimate - 1.96 * std.error,
    conf.high = estimate + 1.96 * std.error,
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE ~ ""
    ),
    quarter = factor((event_time + 2) %% 4 + 1, levels = 1:4, labels = c("Q1", "Q2", "Q3", "Q4"))
  )

print(event_table_tali)


plot_event_tali <- ggplot(
  event_table_tali, aes(x = event_time, y = estimate, color = quarter)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2) +
  scale_color_brewer(palette = "Set1", name = "Quarter") +
  geom_text(
    aes(label = signif),
    vjust = -2,          # Sternchen oberhalb der Punkte
    size = 4,
    show.legend = FALSE
  ) +
  labs(
    x = "Quarters relative to Q3 2021",
    y = "Estimated effect on log(NTL + 1)",
    caption = "Notes: *** p < 0.001, ** p < 0.01, * p < 0.05, . p < 0.1.
Error bars show 95% confidence intervals.
Model includes district fixed effects and quarter fixed effects pooled across all years.
Standard errors are clustered at the province level."
  ) +
  theme_minimal(base_family = "sans")

ggsave(
  filename = "tali_ntl_quart_avg_EvSt_2021Q3_FE_Quarter.png",
  plot     = plot_event_tali,
  path     = here("output", "tali"),
  width    = 8,
  height   = 5,
  dpi      = 300
)


