library(tidyverse)
library(readxl)
library(here)

gdp_raw <- read_csv(here("input", "API_NY.GDP.MKTP.CD_DS2_en_csv_v2_17.csv"), skip = 4)
oda_raw <- read_csv(here("input", "API_DT.ODA.ALLD.CD_DS2_en_csv_v2_101.csv"), skip = 4)


gdp_afg <- gdp_raw %>%
  filter(`Country Name` == "Afghanistan") %>%           # nur 1 Zeile
  select(starts_with("19"), starts_with("20")) %>%      # nur Jahreswerte
  pivot_longer(
    cols = everything(),
    names_to = "year",
    values_to = "gdp"
  ) %>%
  mutate(
    year = as.integer(year),
    gdp = as.numeric(gdp)
  )

oda_afg <- oda_raw %>%
  filter(`Country Name` == "Afghanistan") %>%
  select(starts_with("19"), starts_with("20")) %>%
  pivot_longer(
    cols = everything(),
    names_to = "year",
    values_to = "oda"
  ) %>%
  mutate(
    year = as.integer(year),
    oda = as.numeric(oda)
  )

afg_wb <- gdp_afg %>%
  left_join(oda_afg, by = "year") %>%
  filter(year >= 2001, year <= 2024)

afg_long <- afg_wb %>%
  pivot_longer(
    cols = c(gdp, oda),
    names_to = "series",
    values_to = "value"
  )

library(ggplot2)



ggplot(afg_long, aes(x = year, y = value, color = series)) +
  geom_line(linewidth = 1) +
  theme_minimal() +
  labs(
    title = "Afghanistan: GDP and ODA (2001–2024)",
    x = "Year",
    y = "Value (US$)",
    color = "Series"
  )

scale_factor <- max(afg_wb$gdp, na.rm = TRUE) / max(afg_wb$oda, na.rm = TRUE)


ggplot() +
  geom_line(data = afg_wb, aes(x = year, y = gdp, color = "GDP"), linewidth = 1) +
  geom_line(data = afg_wb, aes(x = year, y = oda * scale_factor, color = "ODA"), linewidth = 1) +
  
  scale_y_continuous(
    name = "GDP (current US$)",
    sec.axis = sec_axis(~ . / scale_factor, name = "ODA (current US$)")
  ) +
  
  scale_color_manual(
    values = c("GDP" = "darkgreen", "ODA" = "steelblue")
  ) +
  
  labs(
    x = "Year",
    color = ""
  ) +
  
  theme_minimal()


ggsave(
  here("output", "Desc_maps", "afg_gdp_oda_2001_2024.png"),
  width = 8,
  height = 4
)
library(scales)

# Skalierungsfaktor zwischen GDP und ODA bestimmen
scale_factor <- max(afg_wb$gdp, na.rm = TRUE) / max(afg_wb$oda, na.rm = TRUE)

ggplot() +
  # GDP links (in Milliarden)
  geom_line(
    data = afg_wb,
    aes(x = year, y = gdp / 1e9, color = "GDP"),
    linewidth = 1
  ) +
  
  # ODA rechts (in Milliarden)
  geom_line(
    data = afg_wb,
    aes(x = year, y = (oda * scale_factor) / 1e9, color = "ODA"),
    linewidth = 1
  ) +
  
  scale_y_continuous(
    name = "GDP (billions USD, current)",
    
    sec.axis = sec_axis(
      trans = ~ (. * 1e9 / scale_factor) / 1e9,   # erst zurückskalieren, dann in Mrd umrechnen
      name = "ODA (billions USD, current)"
    )
  ) +
  
  scale_color_manual(
    values = c("GDP" = "darkgreen", "ODA" = "steelblue")
  ) +
  
  labs(
    x = "Year",
    color = ""
  ) +
  
  theme_minimal() +
  theme(
    axis.title.y.left = element_text(color = "darkgreen"),
    axis.title.y.right = element_text(color = "steelblue"),
    axis.text.y.left = element_text(color = "darkgreen"),
    axis.text.y.right = element_text(color = "steelblue")
  )

ggsave(
  here("output", "Desc_maps", "afg_gdp_oda_2001_2024_1.png"),
  width = 8,
  height = 4
)
