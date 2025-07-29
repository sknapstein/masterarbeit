library(dplyr)
library(tidyr)
library(fixest)
library(broom)
library(here)
library(readr)
library(sf)
library(stringr)



# hier könnte ich einmal untersuchen ob Distrikte, die contested waren, eine andere entwicklung hatten
# die idee dahinter wäre dass es dort mehr konflikte gab und dadurch eine befriedung durch die taliban sich positiv auf die wirtschaft ausgewirkt hat

# grenzwert ändern

# 4 = Government controlled (August 8 '21)
# 3 = Contested (August 8 '21)
# 2 = Taliban controlled since May 1
# 1 = Taliban controlled since April 8

# ist die frage ob man noch kontrollieren müsste bei wie vielen distrikten nur der durchschnitt 3 ist
# aber der distrikt eigentlich nicht "umkämpft" ist

ntl_tali <- readRDS(here("output", "ntl_tali.rds"))


ntl_tali %>%
  st_drop_geometry() %>%
  filter(is.na(tali_valu)) %>%
  nrow()

# 81 Distrikte sind contested
# in diesem datensatz hat tali_valu nicht funktioniert, aber 50 Zeilen haben kein tali_valu, was für mehrere gemergte distrikte steht
# aber ich kann nicht einsehen, ob die verschiedene werte hatten (nicht contested sind)
# TODO das müsste man nochmal überprüfen

ntl_tali <- ntl_tali %>%
  mutate(
    contested_bin = case_when(
      tali_value == 3 ~ 1,
      !is.na(tali_value) ~ 0,
      TRUE ~ NA_real_  # NA, falls tali_value fehlt
    )
  )


# 1. Long Format vorbereiten
did_data_tali <- ntl_tali %>%
  select(GID_2, contested_bin,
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
    treat_year = if_else(contested_bin == 1, 2021L, NA_integer_),  # nur für behandelte Distrikte gesetzt
    rel_year = year - treat_year  # wird bei Kontrollgruppe automatisch NA
  )

# 2. Event-Study: DiD über Zeit (Treatment vs. Control)
# Kontrollgruppen bleiben erhalten, rel_year ist dort NA → sauber
eventstudy_tali <- feols(
  ln_ntl ~ i(rel_year, ref = 0) | GID_2,
  data = did_data_tali,
  cluster = ~GID_2
)

# Only unit fixed effects (GID_2) are included.
# Time variation is captured by rel_year dummies;
# including both i(rel_year) and year fixed effects causes perfect collinearity.


# Only unit fixed effects (GID_2) are included.
# Time effects are captured via i(rel_year), so year fixed effects are not added separately.

# Speicherort festlegen
png(filename = here("output", "did_tali", "eventstudy_contested_plot.png"),
    width = 800, height = 600, res = 150)

iplot(eventstudy_tali,
      ref.line = 0,
      main = "Event Study: Contested vs. Non-Contested Districts",
      xlab = "Years relative to Taliban takeover (2021)",
      ylab = "Effect on log(NTL + 1)")

# Grafik schließen und speichern
dev.off()

# Schriftliche Ergebnisse extrahieren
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

# Ausgabe anzeigen
print(eventstudy_table)

# Als CSV speichern
write_csv(eventstudy_table, here("output", "did_tali", "eventstudy_contested_results.csv"))


# ergbnisse eher schlecht
# Interpretation der Event-Study-Ergebnisse:
# ----------------
# → Kurzfristig keine Wirkung nach Taliban-Kontrolle, aber nach 3 Jahren positiver Effekt in contested Distrikten.
# → Allerdings zeigen die Pre-Trends (insb. Jahr -2), dass die Annahme paralleler Trends verletzt sein könnte.
# → Daher sollte Kausalität mit Vorsicht interpretiert und ggf. Robustness-Checks ergänzt werden.

# TODOs für Robustheit und Erweiterung der Event-Study
# -----------------------------------------------------

# 1. Pre-Trend-Test:
#    - Prüfen, ob die rel_year-Koeffizienten für Jahre < 0 gemeinsam Null sind.
#    - Beispiel: waldtest(eventstudy_tali, keep = ~ rel_year %in% c(-3, -2, -1))

# 2. Alternativer Referenzzeitpunkt:
#    - Statt ref = 0 → auch ref = -1 verwenden, um direkten Vorher-Nachher-Vergleich zu stärken.

# 3. Alternative Kontrollgruppen:
#    - Ausschließen von Distrikten mit tali_value == NA oder tali_value == 1 (früh kontrolliert)
#    - Mögliche Gruppen: only 2 vs. 3, oder nur 3 vs. 4, etc.

# 4. Kontrolle für Trends vor Treatment:
#    - Interaktion von Zeittrend mit Gruppe: z.B. ln_ntl ~ rel_year + year*contested_bin

# 5. Fixed Effects erweitern:
#    - Zeit-FEs hinzufügen: z.B. ln_ntl ~ i(rel_year, ref = 0) | GID_2 + year
#    - Alternative: clustern auf Provinzebene

# 6. Heterogenitätsanalysen:
#    - Unterscheiden zwischen unterschiedlichen Typen contested Distrikte (z. B. Dauer, Region, tali_value-Mix)
#    - Interaktion mit Startwerten (z. B. ln_ntl im Jahr 2019)

# 7. Placebo-Treatment:
#    - Falsches Treatmentjahr zuweisen (z. B. 2019), um Test auf Scheineffekte durchzuführen.

# 8. Umgang mit Aggregierten Distrikten:
#    - Fälle mit NA in tali_value separat analysieren
#    - Prüfen, ob diese Distrikte systematisch anders sind (Größe, Region etc.)

# 9. Gewichtung nach Bevölkerung:
#    - Falls Daten verfügbar: Effekt gewichtet nach Distriktgröße oder Einwohnerzahl.

# 10. Validierung mit anderen Quellen:
#    - z. B. ACLED-Daten zur Konfliktdichte prüfen: Korrelation mit tali_value?
