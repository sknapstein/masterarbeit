library(tidyverse)
library(sf)
library(ggplot2)
library(viridis)# für schöne Farbskalen
library(here)
library(terra)

# liniendiagramm NTL über alle distrikte erstellen


gadm0 <- vect(here("input", "Geo", "gadm41_AFG_0.shp"))
years <- 2018:2024
viirs_dir <- here("input", "VNL annual")
ntl_list <- list()

for (year in years) {
  file_pattern <- paste0("VNL_npp_", year, "_global")
  viirs_file <- list.files(viirs_dir, pattern = file_pattern, full.names = TRUE)
  
  if (length(viirs_file) == 0) {
    warning("No file found for year ", year)
    next
  }
  
  message("Processing ", year)
  r <- rast(viirs_file[1])
  r_crop <- crop(r, gadm0)
  r_mask <- mask(r_crop, gadm0)
  
  # Mittelwert berechnen
  ntl_value <- global(r_mask, mean, na.rm = TRUE)[1, 1]
  ntl_list[[as.character(year)]] <- ntl_value
}

# Ergebnis zusammenfassen
ntl_total_afg <- tibble(
  year = as.integer(names(ntl_list)),
  ntl_mean = unlist(ntl_list)
)

# Plot
ggplot(ntl_total_afg, aes(x = year, y = ntl_mean)) +
  geom_line(color = "darkgreen", size = 1.2) +
  geom_point() +
  labs(
    title = "Mean Nighttime Light Intensity in Afghanistan (2018–2024)",
    x = "Year", y = "Mean NTL (unlogged)",
    caption = "Source: VIIRS V2.1/V2.2 | GADM Level 0"
  ) +
  theme_minimal()

# Optional speichern
ggsave(
  filename = here("output", "desc_maps", "ntl_mean_afghanistan_lineplot.png"),
  width = 8, height = 5, dpi = 300
)


#### Das Diagramm ist unerwartet
# nach einem erwartetetn einBruch in 2022
# übersteigt der  Wert für 2023 alle Werte bis 2018 und 2024 steigt noch höher

# diesen graph überprüfen mit allgemeinen ntl yearly daten, die gar nicht summiert werden müssen

head(df_ntl)

plot_ntl_2020_raw <- sf_ntl_annu_final %>%
  ggplot() +
  geom_sf(aes(fill = NTL_2020_avg_masked_mean), color = "white", size = 0.1) +
  scale_fill_viridis_c(name = "NTL 2020", option = "C") +
  labs(
    title = "Nighttime Lights Intensity (2020)",
    subtitle = "District level, VIIRS data",
    caption = "Source: VIIRS V2.1"
  ) +
  theme_minimal()

ggsave(
  filename = here("output", "desc_maps", "ntl_raw_2020_map.png"),
  plot = plot_ntl_2020_raw,
  width = 8, height = 6, dpi = 300
)


plot_ntl_2020 <- sf_ntl_annu_final %>%
  mutate(ln_NTL_2020 = log(NTL_2020_avg_masked_mean + 1e-6)) %>%  # Avoid log(0)
  ggplot() +
  geom_sf(aes(fill = ln_NTL_2020), color = "white", size = 0.1) +
  scale_fill_viridis_c(name = "ln(NTL 2020)", option = "C") +
  labs(
    title = "Log Nighttime Lights Intensity (2020)",
    subtitle = "District level, VIIRS data",
    caption = "Source: VIIRS V2.1"
  ) +
  theme_minimal()

# Speichern
ggsave(
  filename = here("output", "desc_maps", "ntl_log_2020_map.png"),
  plot = plot_ntl_2020,
  width = 8, height = 6, dpi = 300
)

# Karte 2: Veränderung ln(NTL) 2020–2022
sf_ntl_annu_analy <- sf_ntl_annu_final %>%
  mutate(
    ln_NTL_2020 = log(NTL_2020_avg_masked_mean + 1),
    ln_NTL_2022 = log(NTL_2022_avg_masked_mean + 1),
    ln_diff = ln_NTL_2022 - ln_NTL_2020
  )



plot_ntl_diff <- sf_ntl_annu_analy %>%
  ggplot() +
  geom_sf(aes(fill = ln_diff), color = "white", size = 0.1) +
  scale_fill_gradient2(
    low = "red", mid = "grey", high = "blue", midpoint = 0,
    name = "Change in ln(NTL+1)"
  ) +
  ggspatial::annotation_scale( pad_x = unit(9, "cm"),
                               pad_y = unit(0, "cm")) +
  theme_minimal()

plot_ntl_diff

# Speichern
ggsave(
  filename = here("output", "desc_maps", "ntl_log_diff_2020_2022_map.png"),
  plot = plot_ntl_diff,
  width = 8, height = 6, dpi = 300
)



#########
# Deskriptive analys
### JETZT

summary(sf_ntl_annu_analy$ln_diff)
quantile(sf_ntl_annu_analy$ln_diff, probs = c(0.05, 0.25, 0.5, 0.75, 0.95))

sf_ntl_annu_analy %>%
  arrange(ln_diff) %>%
  mutate(cum_share = cumsum(abs(ln_diff)) / sum(abs(ln_diff))) %>%
  slice_head(n = 10)


library(ggplot2)

hist_ln_diff <- ggplot(sf_ntl_annu_analy, aes(x = ln_diff)) +
  geom_histogram(
    bins = 50,
    fill = "grey70",
    color = "white"
  ) +
  labs(
    x = "Change in log Nighttime Lights (2020–2022)",
    y = "Number of districts",
  ) +
  theme_minimal()

hist_ln_diff

ggsave(
  filename = here(
    "output",
    "Desc_maps",
    "ntl_ntl_2020_2022_hist_ln_diff.png"
  ),
  plot = hist_ln_diff,
  width = 7,
  height = 5,
  dpi = 300
)

#top 30 für appendix tabelle

library(dplyr)
library(sf)
library(gt)

top30_tbl <- sf_ntl_annu_analy %>%
  st_drop_geometry() %>%                 # <<< WICHTIG
  filter(!is.na(ln_diff)) %>%
  arrange(ln_diff) %>%
  slice(1:30) %>%
  mutate(
    pct_change = (exp(ln_diff) - 1) * 100
  ) %>%
  select(
    Province = NAME_1,
    District = NAME_2,
    ln_diff,
    pct_change
  )


library(gt)

top30_tbl %>%
  gt() %>%
  fmt_number(
    columns = ln_diff,
    decimals = 3
  ) %>%
  fmt_number(
    columns = pct_change,
    decimals = 1
  ) %>%
  cols_label(
    Province   = "Province",
    District   = "District",
    ln_diff    = "Log change NTL",
    pct_change = "Change (%)"
  ) %>%
  tab_header(
    title = "Top 30 districts with the largest decline in nighttime lights (2020–2022)"
  )

library(gt)

gt_top30 <- top30_tbl %>%
  gt() %>%
  fmt_number(
    columns = ln_diff,
    decimals = 3
  ) %>%
  fmt_number(
    columns = pct_change,
    decimals = 1
  ) %>%
  cols_label(
    Province   = "Province",
    District   = "District",
    ln_diff    = "Log change NTL",
    pct_change = "Change (%)"
  ) %>%
  tab_header(
    title = "Top 30 districts with the largest decline in nighttime lights (2020–2022)"
  )

gtsave(
  gt_top30,
  here(
    "output",
    "Desc_maps",
    "ntl_ntl_2020_2022_top30_ln_diff.html"
  )
)


### cummulative dings

library(dplyr)
library(ggplot2)

cum_df <- sf_ntl_annu_analy %>%
  filter(!is.na(ln_diff)) %>%
  arrange(ln_diff) %>%                    # stärkster Rückgang zuerst
  mutate(
    district_rank = row_number(),
    share_districts = district_rank / n(),
    cum_effect = cumsum(ln_diff),
    share_effect = cum_effect / sum(ln_diff)
  )

cum_plot <- ggplot(cum_df, aes(x = share_districts, y = share_effect)) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x = "Share of districts",
    y = "Share of total change in log NTL",
    title = "Cumulative contribution of districts to total NTL change"
  ) +
  theme_minimal()

cum_plot



####
#BEOBACHTUNGEN

#1 Die Distrikte, die von anfang an eine sehr wenig NTL aufweisen, haben auch sehr wenig Veränderung!
#1,5 glaub, die mit positiver entwicklung hatten tendenziell auch weniger NTL 2020

#2 Provinzen untersuchen, ob manche häufiger vorkommen

#3 große städte scheinen auch weniger affected


#kleine Analyse


# Quartilsgrenzen berechnen
quantiles <- quantile(sf_ntl_annu_analy$ln_diff, probs = c(0.25, 0.75), na.rm = TRUE)

sf_ntl_annu_quant <- sf_ntl_annu_analy %>%
  mutate(change_category = case_when(
    ln_diff <= quantiles[[1]] ~ "Bottom 25%",
    ln_diff >= quantiles[[2]] ~ "Top 25%",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(change_category)) %>%
  group_by(NAME_1, change_category) %>%
  summarise(n = n(), .groups = "drop") %>%
  arrange(change_category, desc(n))

head(sf_ntl_annu_quant)

ggplot(sf_ntl_annu_quant, aes(x = reorder(NAME_1, n), y = n, fill = change_category)) +
  geom_col(position = "dodge") +
  coord_flip() +  # für bessere Lesbarkeit der Provinznamen
  scale_fill_manual(values = c("Bottom 25%" = "red", "Top 25%" = "blue")) +
  labs(
    title = "Number of Districts per Province in Top and Bottom 25% of ln(NTL) Change",
    x = "Province",
    y = "Number of Districts",
    fill = "Change Category"
  ) +
  theme_minimal()

ggsave(
  filename = here("output", "desc_maps", "ntl_diff_quartiles_barplot.png"),
  width = 9, height = 6, dpi = 300
)

# BOTTOM25

plot_bottom25 <- sf_ntl_annu_quant %>%
  filter(change_category == "Bottom 25%") %>%
  ggplot(aes(x = reorder(NAME_1, n), y = n)) +
  geom_col(fill = "red") +
  coord_flip() +
  labs(
    title = "Districts in Bottom 25% of ln(NTL) Change (2020–2022)",
    subtitle = "Strongest declines in nighttime light intensity",
    x = "Province",
    y = "Number of Districts"
  ) +
  theme_minimal()

ggsave(
  filename = here("output", "desc_maps", "ntl_bottom25_barplot.png"),
  plot = plot_bottom25,
  width = 8, height = 6, dpi = 300
)

# TOP25

plot_top25 <- sf_ntl_annu_quant %>%
  filter(change_category == "Top 25%") %>%
  ggplot(aes(x = reorder(NAME_1, n), y = n)) +
  geom_col(fill = "blue") +
  coord_flip() +
  labs(
    title = "Districts in Top 25% of ln(NTL) Change (2020–2022)",
    subtitle = "Strongest increases in nighttime light intensity",
    x = "Province",
    y = "Number of Districts"
  ) +
  theme_minimal()

ggsave(
  filename = here("output", "desc_maps", "ntl_top25_barplot.png"),
  plot = plot_top25,
  width = 8, height = 6, dpi = 300
)


# Vielleicht verzerrt durch andere absolute Distriktanzahl

# RELATIV ausrechen

total_districts <- sf_ntl_annu_analy %>%
  st_drop_geometry() %>%
  count(NAME_1, name = "n_total")


sf_ntl_annu_quant_rel <- sf_ntl_annu_quant %>%
  left_join(total_districts, by = "NAME_1") %>%
  mutate(n_rel = n / n_total)


plot_bottom25_rel <- sf_ntl_annu_quant_rel %>%
  filter(change_category == "Bottom 25%") %>%
  ggplot(aes(x = reorder(NAME_1, n_rel), y = n_rel)) +
  geom_col(fill = "red") +
  coord_flip() +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(
    title = "Share of Districts in Bottom 25% (by Province)",
    subtitle = "Relative to total number of districts per province",
    x = "Province",
    y = "Share of Districts"
  ) +
  theme_minimal()

ggsave(
  filename = here("output", "desc_maps", "ntl_bottom25_share_barplot.png"),
  plot = plot_bottom25_rel,
  width = 8, height = 6, dpi = 300
)


plot_top25_rel <- sf_ntl_annu_quant_rel %>%
  filter(change_category == "Top 25%") %>%
  ggplot(aes(x = reorder(NAME_1, n_rel), y = n_rel)) +
  geom_col(fill = "blue") +
  coord_flip() +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(
    title = "Share of Districts in Top 25% (by Province)",
    subtitle = "Relative to total number of districts per province",
    x = "Province",
    y = "Share of Districts"
  ) +
  theme_minimal()

ggsave(
  filename = here("output", "desc_maps", "ntl_top25_share_barplot.png"),
  plot = plot_top25_rel,
  width = 8, height = 6, dpi = 300
)


####### ARCHIV ########


### ICH GLAUB DIESE VORGEHENSWEISE IST METHODISCH NICHT GANZ SAUBER
### ES KOMMT ETWAS ANDERES HERAUS ALS BEI DEN "NORMALEN" JAHRESWERTEN VIIRS
### KÖNNTE MIR VORSTELLEN DASS BEI DER GLEICHWERTIGEN AGGREGATION DER DISTRIKTE DIE GRÖßEN NICHT BERÜCKSICHTIGT WERDEN UND DESWEGEN ANDERE VERZERRTE WERTE RAUSKOMMEN

# Alle Spaltennamen mit NTL
ntl_cols <- sf_ntl_annu_final %>%
  st_drop_geometry() %>%
  select(starts_with("NTL_")) %>%
  names()

# Reshape + Summieren
ntl_total_per_year <- sf_ntl_annu_final %>%
  st_drop_geometry() %>%
  select(all_of(ntl_cols)) %>%
  pivot_longer(cols = everything(), names_to = "year", values_to = "ntl") %>%
  mutate(year = as.integer(str_extract(year, "\\d{4}"))) %>%
  group_by(year) %>%
  summarise(total_ntl = sum(ntl, na.rm = TRUE))

# Liniendiagramm
ggplot(ntl_total_per_year, aes(x = year, y = total_ntl)) +
  geom_line(size = 1.2, color = "darkblue") +
  geom_point(color = "black") +
  labs(
    title = "Total Nighttime Lights Across All Districts",
    subtitle = "Sum of raw NTL values",
    x = "Year", y = "Total NTL"
  ) +
  theme_minimal()

ggsave(
  filename = here("output", "desc_maps", "ntl_total_sum_over_years.png"),
  width = 8, height = 5, dpi = 300
)

# Histogrammmmm über NTL 2020


ntl_poppy <- readRDS(here("output", "cache","ntl_poppy.rds"))

sum(ntl_poppy$`NTL_2020_avg_masked_mean` == 0, na.rm = TRUE)

sum(ntl_poppy$`NTL_2020_avg_masked_mean` < 0.01, na.rm = TRUE)


# Histogramm der 2020-POPPY-Spalte
histogram_2020 <- ntl_poppy %>%
  st_drop_geometry() %>%
  ggplot(aes(x = `NTL_2020_avg_masked_mean`)) +
  geom_histogram(bins = 30, color = "white") +
  labs(
    x = "NTL values in 2020",
    y = "Count"
  ) +
  theme_minimal()

histogram_2020

ggsave(
  filename = "histogram_NTL_2020.png",
  plot = histogram_2020,
  path = here("output", "desc_maps"),
  width = 7,
  height = 6,
  dpi = 300
)
