library(dplyr)
library(tidyr)
library(fixest)
library(broom)
library(here)
library(readr)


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
    rel_year = year - treat_year  # wird bei Kontrollgruppe automatisch NA
  )

# 2. Event-Study: DiD über Zeit (Treatment vs. Control)
# Kontrollgruppen bleiben erhalten, rel_year ist dort NA → sauber
eventstudy_tali <- feols(
  ln_ntl ~ i(year, tali_cont_bin_1, ref = 2020) | GID_2 + year,
  data = did_data_tali,
  cluster = ~GID_1
)




# Speicherort festlegen
png(filename = here("output", "tali", "eventstudy_tali_plot.png"),
    width = 800, height = 600, res = 150)

iplot(eventstudy_tali,
      ref.line = 0,
      main = "Event Study: Taliban Control vs. Non-Controlled Districts",
      xlab = "Years relative to 2021",
      ylab = "Effect on log(NTL + 1)")


# Lade broom, falls nicht geladen
library(broom)

# Extrahiere tidy-Ergebnisse inkl. Konfidenzintervallen
eventstudy_table <- tidy(eventstudy_tali, conf.int = TRUE)

# Optional: Speichern als LaTeX-Tabelle
library(modelsummary)
#bin mir bei dem modell nicht so sicher
modelsummary(
  list("Event Study TALI" = eventstudy_tali),
  output = here("output", "tali", "tali_ntl_year_2021_EvSt.tex"),
  stars = TRUE,
  gof_omit = "IC|Log|Adj|Within|Pseudo|Std.Errors"
)

## Ich will eine tabelle sehen
library(knitr)  

eventstudy_table <- tidy(eventstudy_tali) %>%
  filter(str_detect(term, "year::")) %>%
  mutate(
    # Event-Zeit extrahieren (z. B. -3, -2, 0, 1, ...)
    event_time = as.integer(str_extract(term, "(?<=year::)-?\\d+")),
    
    # Signifikanzsterne hinzufügen
    significance = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01 ~ "**",
      p.value < 0.05 ~ "*",
      p.value < 0.1 ~ ".",
      TRUE ~ ""
    )
  ) %>%
  select(event_time, estimate, std.error, p.value, significance) %>%
  arrange(event_time)

# 2. Ausgabe als einfache Tabelle
kable(eventstudy_table, digits = 3, caption = "Event Study: Effects of TALI Treatment (Reference Year: 2020)")


# Extrahiere tidy-Daten mit Konfidenzintervallen
library(ggplot2)
library(stringr)


eventstudy_df <- tidy(eventstudy_tali, conf.int = TRUE) %>%
  filter(str_detect(term, "tali_cont_bin_1")) %>%
  mutate(
    year = as.integer(str_extract(term, "\\d{4}"))
  )

ggplot(eventstudy_df, aes(x = year, y = estimate)) +
  geom_point() +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2) +
  geom_vline(xintercept = 2020, linetype = "dashed") +
  geom_hline(yintercept = 0, linetype = "solid", color = "gray40") +
  labs(
    title = "Event Study: Effect of TALI Treatment",
    subtitle = "Reference year: 2020",
    x = "Year",
    y = "Estimated effect (ln_ntl)"
  ) +
  theme_minimal()


# Optional: Speichern als PNG
ggsave(here("output", "tali", "tali_ntl_year_2021_EvSt.png"), width = 8, height = 5)





# Grafik schließen und speichern
dev.off()

# schriftliche ergebnisse

eventstudy_table <- tidy(eventstudy_tali, conf.int = TRUE) %>%
  filter(grepl("rel_year::", term)) %>%
  mutate(
    year_relative = as.integer(gsub("rel_year::", "", term)),
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01 ~ "**",
      p.value < 0.05 ~ "*",
      p.value < 0.1 ~ ".",
      TRUE ~ ""
    )
  ) %>%
  select(year_relative, estimate, std.error, conf.low, conf.high, p.value, signif)

print(eventstudy_table)

write_csv(eventstudy_table, here("output", "tali", "eventstudy_tali_manual.csv"))




#--------------------------------------------
#QUARTERLY
#--------------------------------------------



sf_ntl_quarterly <- readRDS(here("output", "cache", "sf_ntl_quarterly.rds"))

library(sf)

ntl_quart_tali <- left_join(
  ntl_tali %>%
    select(-starts_with("NTL_")),
  sf_ntl_quarterly %>%
    st_drop_geometry() %>%  # Geometrie entfernen
    select(ID, starts_with("NTL_")),
  by = "ID"
)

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
    ln_ntl     = log(ntl + 1)
  ) %>%
  filter(event_time >= -8, event_time <= 8)

# Modell schätzen (Referenz = Q2 2021 ⇒ event_time = -1)
model_event_tali <- feols(
  ln_ntl ~ i(event_time, tali_cont_bin_1, ref = -1) | GID_2 + time_id,
  data    = ntl_quart_event_tali,
  cluster = ~GID_1
)

#Ergebniss in Tabelle

event_table_tali <- tidy(model_event_tali) %>%
  filter(grepl("^event_time::", term)) %>%
  mutate(
    event_time = as.integer(sub("event_time::(-?\\d+):tali_cont_bin_1", "\\1", term)),
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      p.value < 0.1   ~ ".",
      TRUE ~ ""
    )
  )

print(event_table_tali)


plot_event_tali <- ggplot(event_table_tali, aes(x = event_time, y = estimate)) +
  geom_col(fill = "steelblue") +
  geom_errorbar(
    aes(ymin = estimate - 1.96 * std.error, ymax = estimate + 1.96 * std.error),
    width = 0.2
  ) +
  geom_text(aes(label = signif), vjust = -0.5, size = 5) +
  geom_vline(xintercept = -0.5, linetype = "dashed", color = "red") +
  geom_hline(yintercept = 0, linetype = "solid", color = "gray40") +
  labs(
    title = "Event Study: Effect of prior Taliban control (April 2021)",
    x = "Event Time (Quartale, ref = 2021 Q2)",
    y = "Estimated effect on log(NTL + 1)"
  ) +
  theme_minimal(base_family = "sans")

ggsave(
  filename = "tali_ntl_quart_EvSt_2021Q3.png",
  plot     = plot_event_tali,
  path     = here("output", "tali"),
  width    = 8,
  height   = 5,
  dpi      = 300
)

