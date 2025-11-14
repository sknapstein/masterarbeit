library(here)
library(sf)
library(dplyr)
library(tidyr)
library(fixest)
library(ggplot2)
library(stringr)
library(modelsummary)



sf_ntl_annu_final <- readRDS(here("output", "cache", "sf_ntl_annu_final.rds"))
sf_ntl_quarterly <- readRDS(here("output", "cache", "sf_ntl_quarterly_avg.rds"))
gadm_with_military <- readRDS(here::here("output","cache", "gadm_with_military.rds"))


# ich muss erst joinen mit NTL

ntl_year_NATO <- left_join(
  gadm_with_military,
  sf_ntl_annu_final %>%
    st_drop_geometry() %>%  # Geometrie entfernen
    select(GID_2, starts_with("NTL_")),
  by = "GID_2"
)

saveRDS(ntl_year_NATO, here("output", "cache", "ntl_year_NATO.rds"))


# 1. Daten umformen
did_data_nato <- ntl_year_NATO %>%
  select(GID_2, GID_1, any_military, starts_with("NTL_")) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = "year",
    names_pattern = "NTL_(\\d{4})_avg_masked_mean",
    values_to = "ntl"
  ) %>%
  mutate(
    year       = as.integer(year),
    ln_ntl     = log(ntl + 1),
    post_2021  = if_else(year >= 2021, 1, 0),
    event_time = year - 2021
  ) 
  
did_data_nato_21 <- did_data_nato %>% filter(year %in% c(2020,2022))

# 2. DiD-Modell (klassisch, ein Treatment-Effekt)
did_nato <- feols(
  ln_ntl ~ i(post_2021, any_military, ref = 0) | GID_2 + year,
  data    = did_data_nato_21,
  cluster = ~GID_1
)

# 3. Ergebnis anzeigen
summary(did_nato)


#html
etable(
  did_nato,
  tex = FALSE,               # → HTML statt LaTeX
  digits = 3,
  file = here::here("output", "NATO", "nato_ntl_year_2021_DiD.html")
)

#TEX
etable(
  did_nato,
  tex = TRUE,               # → HTML statt LaTeX
  digits = 3,
  file = here::here("output", "NATO", "nato_ntl_year_2021_DiD.tex")
)




#-----------
#Event Study Year
#-----------


did_data_nato_event <- did_data_nato %>%
  filter(year %in% 2018:2024)


# 2. Event Study Modell (Referenz = 2020 → event_time = -1)
event_model_nato <- feols(
  ln_ntl ~ i(event_time, any_military, ref = -1) | GID_2 + year,
  data    = did_data_nato_event,
  cluster = ~GID_1
)

#bei cluster GID_2 sind die effekte sogar größer!


summary(event_model_nato)


modelsummary(
  event_model_nato,
  stars = TRUE,
  gof_omit = "Adj|Pseudo|Log|F|Within",
  fmt = 3,
  table_format = "latex_tabular",
  output = here("output", "nato", "nato_ntl_year_EventStudy.tex")
)


# Darstellungen

ev_st_nato_y <- tidy(event_model_nato) %>%
  filter(grepl("event_time::", term)) %>%
  mutate(
    event_time = as.integer(gsub("event_time::(\\-?\\d+):any_military", "\\1", term)),
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ "(.)",
      TRUE            ~ ""
    )
  ) %>%
  select(event_time, estimate, std.error, p.value, signif)

# Tabelle für Quarto

library(gt)

gt_table <- ev_st_nato_y %>%
  mutate(
    estimate_fmt = sprintf("%.3f%s", estimate, signif),
    se_fmt       = sprintf("(%.3f)", std.error)
  ) %>%
  select(event_time, estimate_fmt, se_fmt) %>%
  pivot_longer(cols = -event_time, names_to = "stat", values_to = "value") %>%
  pivot_wider(names_from = event_time, values_from = value) %>%
  gt() %>%
  tab_header(title = "Event Study: NATO Presence Effect") %>%
  tab_spanner(label = "Event Time (t-2021)", columns = -stat) %>%
  cols_label(
    stat = ""
  ) %>%
  fmt_missing(everything(), missing_text = "") %>%
  tab_options(
    table.width = pct(100),
    data_row.padding = px(4),
    column_labels.font.weight = "bold"
  )

gtsave(gt_table, here("output", "nato", "nato_ntl_year_EventStudy.html"))



# Plot
plot_tali_evst <- ggplot(ev_st_nato_y, aes(x = event_time, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dotted") +
  geom_point(size = 2.5) +
  geom_errorbar(aes(ymin = estimate - 1.96 * std.error,
                    ymax = estimate + 1.96 * std.error),
                width = 0.1) +
  geom_text(aes(label = signif), vjust = -0.8, size = 4) +
  scale_x_continuous(breaks = sort(unique(ev_st_one$event_time))) +
  labs(
    title = "Effect of NATO installtions",
    x = "t-2021",
    y = "Estimated Effect on log(NTL + 1)"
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
  filename = "event_study_NATO_2021.png",
  plot = plot_tali_evst,
  path = here("output", "NATO"),
  width = 7,
  height = 4.5,
  dpi = 300
)


#-----------
#Quarterly Event Study
#-----------


ntl_quart_NATO <- left_join(
  gadm_with_military,
  sf_ntl_quarterly %>%
    st_drop_geometry() %>%  # Geometrie entfernen
    select(GID_2, starts_with("NTL_")),
  by = "GID_2"
)

saveRDS(ntl_quart_NATO, here("output", "cache", "ntl_quart_NATO.rds"))


# 1. Daten vorbereiten
did_data_quart_nato <- ntl_quart_NATO %>%
  pivot_longer(
    cols = starts_with("NTL_20"),
    names_to = c("year", "quarter"),
    names_pattern = "^NTL_(\\d{4})Q(\\d)$",
    values_to = "ntl"
  ) %>%
  mutate(
    year        = as.integer(year),
    quarter     = as.integer(quarter),
    time_id     = paste0(year, "Q", quarter),
    ln_ntl      = log(ntl + 1),
    event_time  = (year - 2021) * 4 + (quarter - 3)  # Q3/2021 = 0
  ) %>%
  filter(event_time >= -8, event_time <= 8)

# 2. Event Study Modell
event_model_quart_nato <- feols(
  ln_ntl ~ i(event_time, any_military, ref = -1) | GID_2 + time_id,
  data    = did_data_quart_nato,
  cluster = ~GID_1
)

summary(event_model_quart_nato)


#Ergebniss in Tabelle


ct <- coeftable(event_model_quart_nato)

event_data <- as.data.frame(ct) %>%
  tibble::rownames_to_column("term") %>%
  filter(grepl("^event_time::", term)) %>%
  mutate(
    event_time = as.integer(sub("event_time::(-?\\d+):any_military", "\\1", term)),
    quarter = factor((event_time + 2) %% 4 + 1, levels = 1:4, labels = c("Q1", "Q2", "Q3", "Q4")),
    conf.low   = Estimate - 1.96 * `Std. Error`,
    conf.high  = Estimate + 1.96 * `Std. Error`,
    signif = case_when(
      `Pr(>|t|)` < 0.001 ~ "***",
      `Pr(>|t|)` < 0.01  ~ "**",
      `Pr(>|t|)` < 0.05  ~ "*",
      `Pr(>|t|)` < 0.1   ~ ".",
      TRUE ~ ""
    )
  )

print(event_data)


plot_event_nato <- ggplot(
  event_data, aes(x = event_time, y = Estimate, color = quarter)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dashed")+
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
    title = "Effect of NATO installations",
    subtitle = "FE: District, Quarter (time unit); Clustered SE at Province level",
    x = "Quarters relative to Q3 2021",
    y = "Estimated effect on log(NTL + 1)"
  ) +
  theme_minimal(base_family = "sans")

plot_event_nato

ggsave(
  filename = "nato_ntl_quart_avg_EvSt_2021Q3.png",
  plot     = plot_event_nato,
  path     = here("output", "nato"),
  width    = 8,
  height   = 5,
  dpi      = 300
)


### Mit anderen FE ausprobieren


event_model_quarterFE <- feols(
  ln_ntl ~ i(event_time, any_military, ref = -1) | 
    GID_2 + factor(quarter),
  data    = did_data_quart_nato,
  cluster = ~ GID_1
)

summary(event_model_quarterFE)

ct <- coeftable(event_model_quarterFE)

event_data <- as.data.frame(ct) %>%
  tibble::rownames_to_column("term") %>%
  filter(grepl("^event_time::", term)) %>%
  mutate(
    event_time = as.integer(sub("event_time::(-?\\d+):any_military", "\\1", term)),
    quarter = factor((event_time + 2) %% 4 + 1, levels = 1:4, labels = c("Q1", "Q2", "Q3", "Q4")),
    conf.low   = Estimate - 1.96 * `Std. Error`,
    conf.high  = Estimate + 1.96 * `Std. Error`,
    signif = case_when(
      `Pr(>|t|)` < 0.001 ~ "***",
      `Pr(>|t|)` < 0.01  ~ "**",
      `Pr(>|t|)` < 0.05  ~ "*",
      `Pr(>|t|)` < 0.1   ~ ".",
      TRUE ~ ""
    )
  )


plot_event_nato <- ggplot(
  event_data, aes(x = event_time, y = Estimate, color = quarter)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dashed")+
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
    title = "Effect of NATO installations",
    subtitle = "FE: District, Quarter; Clustered SE at Province level",
    x = "Quarters relative to Q3 2021",
    y = "Estimated effect on log(NTL + 1)"
  ) +
  theme_minimal(base_family = "sans")

plot_event_nato

ggsave(
  filename = "nato_ntl_quart_avg_EvSt_2021Q3_quarterFE.png",
  plot     = plot_event_nato,
  path     = here("output", "nato"),
  width    = 8,
  height   = 5,
  dpi      = 300
)


### anderes modell

event_model_year_and_quarter <- feols(
  ln_ntl ~ i(event_time, any_military, ref = -1) | GID_2 + year + factor(quarter),
  data    = did_data_quart_nato,
  cluster = ~ GID_1
)


ct <- coeftable(event_model_year_and_quarter)

event_data <- as.data.frame(ct) %>%
  tibble::rownames_to_column("term") %>%
  filter(grepl("^event_time::", term)) %>%
  mutate(
    event_time = as.integer(sub("event_time::(-?\\d+):any_military", "\\1", term)),
    quarter = factor((event_time + 2) %% 4 + 1, levels = 1:4, labels = c("Q1", "Q2", "Q3", "Q4")),
    conf.low   = Estimate - 1.96 * `Std. Error`,
    conf.high  = Estimate + 1.96 * `Std. Error`,
    signif = case_when(
      `Pr(>|t|)` < 0.001 ~ "***",
      `Pr(>|t|)` < 0.01  ~ "**",
      `Pr(>|t|)` < 0.05  ~ "*",
      `Pr(>|t|)` < 0.1   ~ ".",
      TRUE ~ ""
    )
  )


plot_event_nato <- ggplot(
  event_data, aes(x = event_time, y = Estimate, color = quarter)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dashed")+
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
    title = "Effect of NATO installations",
    subtitle = "FE: District, Quarter, Year; Clustered SE at Province level",
    x = "Quarters relative to Q3 2021",
    y = "Estimated effect on log(NTL + 1)"
  ) +
  theme_minimal(base_family = "sans")

plot_event_nato

ggsave(
  filename = "nato_ntl_quart_avg_EvSt_2021Q3_quarterANDyearFE.png",
  plot     = plot_event_nato,
  path     = here("output", "nato"),
  width    = 8,
  height   = 5,
  dpi      = 300
)





#####
# Mit Urbanität als FE
#####

urban_index <- readRDS(here("output", "cache", "urban_index.rds"))

did_data_quart_nato <- ntl_quart_NATO %>%
  pivot_longer(
    cols = starts_with("NTL_20"),
    names_to = c("year", "quarter"),
    names_pattern = "^NTL_(\\d{4})Q(\\d)$",
    values_to = "ntl"
  ) %>%
  mutate(
    year        = as.integer(year),
    quarter     = as.integer(quarter),
    time_id     = paste0(year, "Q", quarter),
    ln_ntl      = log(ntl + 1),
    event_time  = (year - 2021) * 4 + (quarter - 3)
  ) %>%
  filter(event_time >= -8, event_time <= 8) %>%
  left_join(
    urban_index %>% 
      st_drop_geometry() %>% 
      select(GID_2, urban_category),
    by = "GID_2"
  )

event_model_quart_nato_urbanFE <- feols(
  ln_ntl ~ i(event_time, any_military, ref = -1) |
    GID_2 + time_id + urban_category,
  data    = did_data_quart_nato,
  cluster = ~GID_1
)

summary(event_model_quart_nato_urbanFE)



ct <- coeftable(event_model_quart_nato_urbanFE)

event_data <- as.data.frame(ct) %>%
  tibble::rownames_to_column("term") %>%
  filter(grepl("^event_time::", term)) %>%
  mutate(
    event_time = as.integer(sub("event_time::(-?\\d+):any_military", "\\1", term)),
    quarter = factor((event_time + 2) %% 4 + 1, levels = 1:4, labels = c("Q1", "Q2", "Q3", "Q4")),
    conf.low   = Estimate - 1.96 * `Std. Error`,
    conf.high  = Estimate + 1.96 * `Std. Error`,
    signif = case_when(
      `Pr(>|t|)` < 0.001 ~ "***",
      `Pr(>|t|)` < 0.01  ~ "**",
      `Pr(>|t|)` < 0.05  ~ "*",
      `Pr(>|t|)` < 0.1   ~ ".",
      TRUE ~ ""
    )
  )


plot_event_nato_uFE <- ggplot(
  event_data, aes(x = event_time, y = Estimate, color = quarter)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dashed")+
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
    title = "Effect of NATO installations",
    subtitle = "FE: District, Time unit (Quarter), Urban category; Clustered SE at Province level",
    x = "Quarters relative to Q3 2021",
    y = "Estimated effect on log(NTL + 1)"
  ) +
  theme_minimal(base_family = "sans")

plot_event_nato

ggsave(
  filename = "nato_ntl_quart_avg_EvSt_2021Q3_uFE.png",
  plot     = plot_event_nato,
  path     = here("output", "nato"),
  width    = 8,
  height   = 5,
  dpi      = 300
)
