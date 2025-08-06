
library(dplyr)
library(tidyr)
library(here)
library(fixest)
library(sf)
library(ggplot2)


### ERSTMAL MIT POPPY DATEN JOINEN ###

sf_ntl_monthly_updated <- readRDS(here("output", "cache", "sf_ntl_monthly_updated.rds"))

d_gadm_joined_final <- readRDS(here("output", "cache", "d_gadm_joined_final.rds"))


# Sicherstellen, dass wir keine Duplikate produzieren
# Temporär die Kombination erzeugen
d_gadm_joined_final <- d_gadm_joined_final %>%
  mutate(ID = row_number())


ntl_month_poppy <- left_join(
  d_gadm_joined_final %>%
    select(ID, `2018`:`2022`),  # nur ID + 2018-2022
  sf_ntl_monthly_updated %>%
    st_drop_geometry(),     # Geometrie entfernen
  by = "ID"
)

# speichern für andere skripte
saveRDS(ntl_month_poppy, file = here::here("output", "cache", "ntl_month_poppy.rds"))

#### JETZT KÖNNEN WIR UNS AN DIE ANALYSE MACHEN

ntl_month_poppy <- ntl_month_poppy %>%
  mutate(dummy_poppy_20 = ifelse(`2020` > 170, 1, 0))


ntl_month_poppy_long <- ntl_month_poppy %>%
  select(ID, dummy_poppy_20, NAME_1, NAME_2, starts_with("NTL_")) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = c("year", "month"),
    names_pattern = "NTL_(\\d{4})(\\d{2})_sum_masked",
    values_to = "ntl"
  ) %>%
  filter(!is.na(ntl), !is.nan(ntl), ntl >= 0) %>%
  mutate(
    year = as.integer(year),
    month = as.integer(month),
    ln_ntl = log(ntl + 1),  # log(ntl+1), um log(0) zu vermeiden
    post = ifelse(year > 2021 | (year == 2021 & month >= 9), 1, 0),
    treated = dummy_poppy_20,
    time_fe = factor(paste(year, month, sep = "-")),
    district_fe = factor(ID),
    event_time = (year - 2021) * 12 + (month - 8)  # 0 = Aug 2021, ref setzen wir später auf Juli
    )

# Schätzung
es_month_poppy <- feols(
  ln_ntl ~ i(event_time, treated, ref = -1) | district_fe + time_fe,
  data = ntl_month_poppy_long,
  cluster = ~NAME_2
)

summary(es_month_poppy)

iplot(es_month_poppy, ref.line = 0, main = "Event Study: Monthly Effects of Taliban Takeover in Poppy Cultivating Districts in 2020 (>170 ha) (Ref: July 2021)")



##### Das Ganze jetzt nochmal als Schleife mit verschiedenen Grenzwerten, um zu testen, ob das einen Unterschied macht. ####
ntl_month_poppy <- ntl_month_poppy %>%
  mutate(dummy_poppy_20_1000 = ifelse(`2020` > 170, 1, 0))


table(ntl_month_poppy$dummy_poppy_20_1000, useNA = "ifany")


thresholds <- c(0, 170, 500, 1000)

# Loop über Grenzwerte
for (th in thresholds) {
  
  # 1. Dummy-Variable setzen
  ntl_month_loop <- ntl_month_poppy %>%
    mutate(dummy_poppy_bin = ifelse(dummy_poppy_20 > th, 1, 0)) %>%
    select(ID, dummy_poppy_bin, NAME_1, NAME_2, starts_with("NTL_")) %>%
    pivot_longer(
      cols = starts_with("NTL_"),
      names_to = c("year", "month"),
      names_pattern = "NTL_(\\d{4})(\\d{2})_sum_masked",
      values_to = "ntl",
      values_transform = list(ntl = as.numeric)
    ) %>%
    filter(!is.na(ntl), ntl >= 0) %>%
    mutate(
      year = as.integer(year),
      month = as.integer(month),
      ln_ntl = log(ntl + 1),
      treated = dummy_poppy_bin,
      time_fe = factor(paste(year, month, sep = "-")),
      district_fe = factor(ID),
      event_time = (year - 2021) * 12 + (month - 8)  # 0 = Aug 2021, ref = Juli 2021
    )
  
  # vor feols() im Loop
  drop_months <- ntl_month_loop %>%
    group_by(event_time) %>%
    filter(length(unique(treated)) == 1) %>%
    pull(event_time) %>%
    unique()
  
  if(length(drop_months) > 0) {
    message("Drop months for threshold ", th, ": ", paste(drop_months, collapse = ", "))
  }
  
  ntl_month_loop <- ntl_month_loop %>%
    filter(!event_time %in% drop_months)
  
  
  # 2. Event-Study Modell schätzen
  es_model <- feols(
    ln_ntl ~ i(event_time, treated, ref = -1, drop = TRUE) | district_fe + time_fe,
    data = ntl_month_loop,
    cluster = ~NAME_2
  )
  
  # 3. Modellkoeffizienten extrahieren
  coef_df <- broom::tidy(es_model, conf.int = TRUE) %>%
    filter(grepl("^treated::", term)) %>%
    mutate(
      event_time = as.numeric(gsub("treated::", "", term)),
      threshold = th
    )
  
  # 4. Plot mit ggplot2
  p <- ggplot(coef_df, aes(x = event_time, y = estimate)) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    geom_vline(xintercept = 0, linetype = "dotted", color = "red") +
    geom_point() +
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2) +
    labs(
      title = paste("Event Study: Monthly Effects (Threshold >", th, ")"),
      x = "Months relative to treatment start (Aug 2021 = 0)",
      y = "Log NTL effect"
    ) +
    theme_minimal()
  
  # 5. Plot speichern
  ggsave(
    here("output", "did_poppy", "monthly", paste0("event_study_threshold_", th, ".png")),
    plot = p, width = 8, height = 6
  )
}

