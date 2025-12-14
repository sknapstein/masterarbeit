library(ggplot2)
library(here)
library(dplyr)
library(ggpattern)
library(sf)
library(tidyr)


# nehmen wir mal das zur hilfe



ntl_year_NATO <- readRDS(here("output", "cache", "ntl_year_NATO.rds"))


ntl_year_nato <- ntl_year_NATO %>%
  select(GID_2, GID_1, starts_with("NTL_")) %>%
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

# --- Durchschnittswerte nur nach Jahr ---
ntl_year_summary_total <- ntl_year_nato %>%
  group_by(year) %>%
  summarise(mean_ln_ntl = mean(ln_ntl, na.rm = TRUE), .groups = "drop")

# --- Plot ---
plot_ntl_trend_total <- ggplot(ntl_year_summary_total, aes(x = year, y = mean_ln_ntl)) +
  geom_line(size = 1.2, color = "green") +
  geom_point(size = 2, color = "green") +
  geom_vline(xintercept = 2021, linetype = "dashed", color = "black") +
  labs(
    title = "Average log(NTL + 1) across all districts",
    x = "Year",
    y = "Mean log(NTL + 1)"
  ) +
  theme_minimal(base_size = 13)

plot_ntl_trend_total

# --- Speichern ---
ggsave(here("output", "ntl_yearly_trend_total.png"),
       plot_ntl_trend_total, width = 7, height = 5)


############
# QUARTERLY
#############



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


# --- Durchschnittswerte über alle Distrikte ---
ntl_quart_summary_total <- ntl_quart_nato_long %>%
  group_by(time_index, year, quarter) %>%
  summarise(mean_ln_ntl = mean(ln_ntl, na.rm = TRUE), .groups = "drop")

# --- Plot ---
plot_ntl_quarter_total <- ggplot(ntl_quart_summary_total, aes(x = time_index, y = mean_ln_ntl)) +
  geom_line(size = 1.1, color = "green") +
  geom_point(size = 1.8, color = "green") +
  geom_vline(xintercept = 2021.5, linetype = "dashed", color = "black") +
  labs(
    title = "Average quarterly log(NTL + 1) across all Districts",
    x = "Quarters",
    y = "Mean log(NTL + 1)"
  ) +
  theme_minimal(base_size = 13)

plot_ntl_quarter_total

# --- Speichern ---
ggsave(here("output", "ntl_quart_avg_trend_total.png"),
       plot_ntl_quarter_total, width = 8, height = 5)



###################
# Opium Anabua
##################

library(tidyverse)
library(here)

# ---- 1. Daten ----
poppy_values <- c(
  71000, 54000, 57000, 58000, 64000, 91000, 82000, 8000, 74000, 80000,
  131000, 104000, 165000, 193000, 157000, 123000, 123000, 131000, 154000,
  209000, 224000, 183000, 201000, 328000, 263000, 163000, 224000, 177000,
  233000, 10800
)

years <- 1994:2023

poppy_df <- tibble(
  year = years,
  area_ha = poppy_values
)

# Prüfen: gleiche Länge?
stopifnot(length(years) == length(poppy_values))

# ---- 2. Events definieren ----
events <- tibble(
  event_year = c(2001, 2021, 2022),
  label = c(
    "First Taliban Poppy Ban",
    "Taliban Takeover",
    "Poppy Ban Announcement"
  )
)

# ---- 3. Plot ----
p <- ggplot(poppy_df, aes(x = year, y = area_ha)) +
  geom_line(color = "darkgreen", size = 1) +
  geom_point(color = "darkgreen", size = 1.5) +
  
  # Events als gestrichelte Linien
  geom_vline(
    data = events,
    aes(xintercept = event_year),
    linetype = "dashed",
    color = "grey"
  ) +
  
  # Labels oberhalb der Linien
  geom_text(
    data = events,
    aes(
      x = event_year,
      y = max(poppy_df$area_ha) * 1.0,
      label = label
    ),
    angle = 90,
    hjust = 1,
    vjust = -0.2,
    size = 2,
    color = "grey"
  ) +
  
  scale_y_continuous(labels = scales::comma) +
  labs(
    x = "Year",
    y = "Cultivation Area (ha)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.margin = margin(20, 20, 20, 20)
  )

p

# ---- 4. Speichern ----
ggsave(
  filename = here("output", "Desc_maps", "poppy_cultivation_timeseries.png"),
  plot = p,
  width = 10,
  height = 6,
  dpi = 300
)


