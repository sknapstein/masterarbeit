library(ggplot2)
library(here)
library(dplyr)
library(ggpattern)
library(sf)
library(tidyr)





gadm_with_military <- readRDS(here::here("output","cache", "gadm_with_military.rds"))

sf_ntl_annu_final <- readRDS(here("output", "cache", "sf_ntl_annu_final.rds"))
sf_ntl_quarterly <- readRDS(here("output", "cache", "sf_ntl_quarterly_avg.rds"))

####
# Erstmal YEARLY
####


ntl_year_NATO <- readRDS(here("output", "cache", "ntl_year_NATO.rds"))

# spaltennamen aufräumen und log erstellen

ntl_year_nato <- ntl_year_NATO %>%
  select(GID_2, GID_1, any_military, starts_with("NTL_")) %>%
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
ntl_year_summary <- ntl_year_nato %>%
  group_by(year, any_military) %>%
  summarise(mean_ln_ntl = mean(ln_ntl, na.rm = TRUE), .groups = "drop")

# --- 3. Plot ---
plot_nato_ntl_trend <- ggplot(ntl_year_summary, aes(x = year, y = mean_ln_ntl, color = factor(any_military))) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  geom_vline(xintercept = 2021, linetype = "dashed", color = "black") +
  labs(
    title = "Average log(NTL + 1) by NATO Installations",
    subtitle = "Districts with vs. without NATO Installations",
    x = "Year",
    y = "Mean log(NTL + 1)",
    color = "Any Military Presence"
  ) +
  theme_minimal(base_size = 13)

plot_nato_ntl_trend

# --- 4. Speichern ---
ggsave(here("output", "nato", "nato_ntl_yearly_trend.png"), plot_nato_ntl_trend, width = 7, height = 5)



## Histogramm

histogram_y <- ggplot(ntl_year_nato, aes(x = ln_ntl, fill = factor(any_military))) +
  geom_histogram(bins = 30, alpha = 0.8, position = "dodge") +
  labs(
    title = "Distribution of yearly log(NTL + 1)",
    x = "log(NTL + 1)",
    y = "Number of Districts",
    fill = "NATO Presence"
  ) +
  theme_minimal(base_size = 13)

ggsave(here("output", "nato", "nato_ntl_yearly_histogram.png"), histogram_y, width = 7, height = 5)



####
# QUARTERLY
####

ntl_quart_NATO <- readRDS(here("output", "cache", "ntl_quart_NATO.rds"))

# ---- Quarterly Descriptive Plot ----
ntl_quart_nato_long <- ntl_quart_NATO %>%
  select(GID_2, any_military, starts_with("NTL_")) %>%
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


ntl_quart_summary <- ntl_quart_nato_long %>%
  group_by(time_index, year, quarter, any_military) %>%
  summarise(mean_ln_ntl = mean(ln_ntl, na.rm = TRUE), .groups = "drop")

plot_nato_ntl_quarter <- ggplot(ntl_quart_summary, aes(x = time_index, y = mean_ln_ntl, color = factor(any_military))) +
  geom_line(size = 1.1) +
  geom_point(size = 1.8) +
  geom_vline(xintercept = 2021.5, linetype = "dashed", color = "black") +
  labs(
    title = "Average quarterly log(NTL + 1) by NATO presence",
    x = "Quarters",
    y = "Mean log(NTL + 1)",
    color = "NATO presence"
  ) +
  theme_minimal(base_size = 13)

ggsave(here("output", "nato", "nato_ntl_quart_avg_trend.png"), plot_nato_ntl_quarter, width = 8, height = 5)



# Histogram

histogram_q <- ggplot(ntl_quart_nato_long, aes(x = ln_ntl, fill = factor(any_military))) +
  geom_histogram(bins = 40, alpha = 0.6, position = "dodge") +
  labs(
    title = "Distribution of quarterly log(NTL + 1)",
    x = "log(NTL + 1)",
    y = "Number of Districts",
    fill = "NATO presence"
  ) +
  theme_minimal(base_size = 13)

ggsave(here("output", "nato", "nato_ntl_quart_avg_histogram.png"), histogram_q, width = 7, height = 5)



#####
# WEITERE ANALYSEN
####

#Outlier Provincen finden

outliers <- ntl_quart_nato_long %>%
  group_by(GID_2) %>%
  summarise(max_ntl = base::max(ntl, na.rm = TRUE)) %>%
  arrange(desc(max_ntl)) %>%
  slice(1:40)

tbl_outliers <- outliers %>%
  left_join(
    ntl_quart_NATO %>% 
      st_drop_geometry() %>% 
      select(GID_2, NAME_1, NAME_2, any_military),
    by = "GID_2"
  ) %>%
  select(NAME_1, NAME_2, max_ntl, any_military)


urban_index <- ntl_quart_nato_long %>%
  group_by(GID_2) %>%
  summarise(max_ntl = base::max(ntl, na.rm = TRUE)) %>%
  mutate(
    percentile = ntile(max_ntl, 100),  # in Prozent aufteilen
    urban_category = case_when(
      percentile >= 95 ~ "major_urban",   # Top 5%
      percentile >= 85 ~ "mid_urban",     # 5–15%
      TRUE ~ "rural"
    )
  )

saveRDS(urban_index, here("output", "cache", "urban_index.rds"))


ntl_quart_nato_long_urban <- ntl_quart_nato_long %>%
  left_join(
    urban_index %>% 
      st_drop_geometry() %>% 
      select(GID_2, urban_category),
    by = "GID_2"
  )

ntl_quart_nato_long_urban %>%
  st_drop_geometry() %>%                     # falls noch sf
  filter(urban_category %in% c("major_urban", "mid_urban")) %>%
  group_by(urban_category) %>%
  summarise(
    n_total = n(),
    n_military = sum(any_military == 1, na.rm = TRUE),
    share_military = n_military / n_total
  )


# tabelle mit den distrikten

district_names <- ntl_quart_NATO %>%
  st_drop_geometry() %>%
  select(GID_2, NAME_1, NAME_2) %>%
  distinct()

urban_index_with_names <- urban_index %>%
  left_join(district_names, by = "GID_2")

saveRDS(urban_index_with_names, here("output", "cache", "urban_index_wNames.rds"))
