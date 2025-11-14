
library(dplyr)
library(tidyr)
library(here)
library(fixest)
library(sf)
library(ggplot2)
library(stringr)


### ERSTMAL MIT POPPY DATEN JOINEN ###

sf_ntl_quarterly <- readRDS(here("output", "cache", "sf_ntl_quarterly_avg.rds"))

# oben habe ich die korrigierte version eingefügt

d_gadm_joined_final <- readRDS(here("output", "cache", "d_gadm_joined_final.rds"))


# Sicherstellen, dass wir keine Duplikate produzieren
# Temporär die Kombination erzeugen
d_gadm_joined_final <- d_gadm_joined_final %>%
  mutate(ID = row_number())


ntl_quart_poppy <- left_join(
  d_gadm_joined_final %>%
    select(ID, `2018`:`2022`),  # nur ID + 2018-2022
  sf_ntl_quarterly %>%
    st_drop_geometry(),     # Geometrie entfernen
  by = "ID"
)

# speichern für andere skripte
saveRDS(ntl_quart_poppy, file = here("output", "cache", "ntl_quart_poppy.rds"))

#### JETZT KÖNNEN WIR UNS AN DIE ANALYSE MACHEN

ntl_quart_poppy <- ntl_quart_poppy %>%
  mutate(dummy_poppy_20_0 = ifelse(`2020` > 0, 1, 0))


ntl_quart_poppy_long <- ntl_quart_poppy %>%
  select(ID, dummy_poppy_20_0, NAME_1, NAME_2, starts_with("NTL_")) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = c("year", "quarter"),
    names_pattern = "NTL_(\\d{4})Q([1-4])",
    values_to = "ntl"
  ) %>%
  filter(!is.na(ntl), !is.nan(ntl), ntl >= 0) %>%
  mutate(
    year = as.integer(year),
    quarter = as.integer(quarter),
    ln_ntl = log(ntl + 1),
    post = ifelse(year > 2021 | (year == 2021 & quarter >= 3), 1, 0),  # ab Q3 2021 = Post
    treated = dummy_poppy_20_0,
    time_fe = factor(paste(year, quarter, sep = "Q")),
    district_fe = factor(ID),
    event_time = (year - 2021) * 4 + (quarter - 3)  # 0 = Q3 2021 (Treatmentstart)
  )


# Schätzung
es_quart_poppy <- feols(
  ln_ntl ~ i(event_time, treated, ref = -1) | district_fe + time_fe,
  data = ntl_quart_poppy_long,
  cluster = ~NAME_1
)

summary(es_quart_poppy)

# Zusammenfassung erzeugen
summ_text <- capture.output(summary(es_quart_poppy))

# Als .txt sichern
writeLines(summ_text, here::here("output", "poppy", "poppy_ntl_quart_avg_2021_EvSt_summary.txt"))


etable(
  es_quart_poppy,
  title   = "Event Study (quarterly; ref: t-1)",
  notes   = "Robust SE clustered at NAME_2. FE: district_fe & time_fe.",
  fitstat = ~ r2 + n,
  se      = "cluster",
  cluster = ~ NAME_1,
  file    = here("output", "poppy", "poppy_ntl_quart_avg_2021_EvSt_etable.html"),
  replace = TRUE
)

# Event study plot mit Quartalfarben

# Koef-Tabelle extrahieren
event_df <- broom::tidy(es_quart_poppy) %>%
  filter(str_detect(term, "^event_time::")) %>%
  mutate(
    event_time = as.integer(str_extract(term, "(?<=event_time::)-?\\d+")),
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



ggplot(event_df, aes(x = event_time, y = estimate, color = quarter)) +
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
    title = "Quarterly Effects of Poppy Cultivating Districts (> 0 ha)",
    subtitle = "FE: District, Quarter (time unit); Clustered SE at Province level",
    x = "Quarters relative to Q3 2021",
    y = "Estimated Effect on log(NTL + 1)"
  ) +
  theme_minimal()

ggsave(
  filename = here::here("output", "poppy", "quarterly", "event_study_quart_avg_colored_th0.png"),
  width = 8, height = 6
)


##### Das Ganze jetzt nochmal als Schleife mit verschiedenen Grenzwerten, um zu testen, ob das einen Unterschied macht. ####



#ntl_month_poppy <- ntl_month_poppy %>%
 # mutate(dummy_poppy_20_1000 = ifelse(`2020` > 170, 1, 0))


#table(ntl_month_poppy$dummy_poppy_20_1000, useNA = "ifany")


thresholds <- c(0, 500, 1000)

for (th in thresholds) {
  
  # Dummy setzen
  ntl_tmp <- ntl_quart_poppy %>%
    mutate(dummy_poppy = ifelse(`2020` > th, 1, 0)) %>%
    select(ID, dummy_poppy, NAME_1, NAME_2, starts_with("NTL_")) %>%
    pivot_longer(
      cols = starts_with("NTL_"),
      names_to = c("year", "quarter"),
      names_pattern = "NTL_(\\d{4})Q([1-4])",
      values_to = "ntl"
    ) %>%
    filter(!is.na(ntl), !is.nan(ntl), ntl >= 0) %>%
    mutate(
      year = as.integer(year),
      quarter = as.integer(quarter),
      ln_ntl = log(ntl + 1),
      treated = dummy_poppy,
      time_fe = factor(paste(year, quarter, sep = "Q")),
      district_fe = factor(ID),
      event_time = (year - 2021) * 4 + (quarter - 3)
    )
  
  # Modell
  es_model <- feols(
    ln_ntl ~ i(event_time, treated, ref = -1) | district_fe + time_fe,
    data = ntl_tmp,
    cluster = ~NAME_2
  )
  
  # Tabelle für ggplot2
  event_df <- broom::tidy(es_model) %>%
    filter(str_detect(term, "^event_time::")) %>%
    mutate(
      event_time = as.integer(str_extract(term, "-?\\d+")),
      estimate = estimate,
      conf.low = estimate - 1.96 * std.error,
      conf.high = estimate + 1.96 * std.error,
      quarter = factor((event_time + 1) %% 4 + 1, levels = 1:4, labels = c("Q1", "Q2", "Q3", "Q4"))
    )
  
  # Plot
  p <- ggplot(event_df, aes(x = event_time, y = estimate, color = quarter)) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    geom_point(size = 2) +
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2) +
    scale_color_brewer(palette = "Set1", name = "Quarter") +
    labs(
      title = paste("Event Study: Taliban Takeover, Threshold >", th),
      subtitle = "Quarterly Log NTL Change (Ref = Q2 2021)",
      x = "Event Time (quarters, rel. to Q3 2021)",
      y = "Estimate with 95% CI"
    ) +
    theme_minimal()
  
  # Speichern
  ggsave(
    filename = here("output", "poppy", "quarterly", paste0("event_study_quart_colo_th", th, ".png")),
    plot = p, width = 8, height = 6
  )
}

