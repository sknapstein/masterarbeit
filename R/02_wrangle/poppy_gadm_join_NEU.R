# hier wird
df_coords_w_province_cleaned <- readRDS(here("output", "cache", "df_coords_w_province_cleaned.rds"))

# mit 
d_gadm <- readRDS(here("output", "cache", "d_gadm.rds"))
# gejoined

library(dplyr)
library(sf)

jahr_cols <- as.character(2001:2022)

# 1. Aggregation: ursprüngliche Distrikte zu Ziel-GADM-Einheiten
poppy_summary <- df_coords_w_province_cleaned %>%
  mutate(poppy_entry = paste(District, " (", Province, ")", sep = "")) %>%
  group_by(mapped_district.y, mapped_province.y) %>%
  summarise(
    across(all_of(jahr_cols), ~ sum(.x, na.rm = TRUE)),
    poppy_dist = paste(poppy_entry, collapse = ", "),
    .groups = "drop"
  ) %>%
  rename(NAME_2 = mapped_district.y, NAME_1 = mapped_province.y)

# 2. Join mit GADM-Shapefile
d_gadm_joined <- d_gadm %>%
  left_join(poppy_summary, by = c("NAME_2", "NAME_1"))

## ÜBERPRÜFEN DER SUMMEN

# Summe im Original (cleaned)
sum_original <- df_coords_w_province_cleaned %>%
  select(all_of(jahr_cols)) %>%
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE))) %>%
  rowSums()

# Summe nach Aggregation

sum_aggregated <- d_gadm_joined %>%
  st_drop_geometry() %>%
  select(all_of(jahr_cols)) %>%
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE))) %>%
  rowSums()


# Vergleich ausgeben
cat("Original-Gesamtsumme:", sum_original, "\n")
cat("Aggregierte Gesamtsumme:", sum_aggregated, "\n")

# Prüfung
if (sum_original == sum_aggregated) {
  cat("HALLELUJA: Die Summen stimmen überein!\n")
} else {
  cat("Kacke, irgendwas stimmt immer noch nicht - try again \n")
}


####SUMME STIMMT ÜBEREIN PRAISE THE LORD####

##ÜBERPRÜFUNG WAS NICHT GEMATCHT WURDE

# Erstelle Join-Key in beiden
keys_gadm <- d_gadm %>% mutate(key = paste(NAME_2, NAME_1)) %>% pull(key)
keys_summary <- poppy_summary %>% mutate(key = paste(NAME_2, NAME_1)) %>% pull(key)

# Fehlende Keys = wurden nicht gejoined → poppy-Daten verloren
fehlende_keys <- setdiff(keys_summary, keys_gadm)

# Zeige betroffene Distrikte
poppy_summary %>%
  mutate(key = paste(NAME_2, NAME_1)) %>%
  filter(key %in% fehlende_keys) %>%
  select(NAME_2, NAME_1, poppy_dist)

#NUR DIE ZU VERNACHLÄSSIGENDEN DISTRIKTE OHNE POPPY ANBAU WURDEN NICHT GEMATCHT


#### JETZT FEHLT NOCH: ZUSAMMENFÜHREN MIT VORHER GEMATCHTEN
## eigentlich wäre es schön dafür noch zu codieren, wie die Distrikte jeweils gematchet wurden
## das habe ich in poppy_gadm_cleanup.R gemacht unten

#jetzt nur noch zusammenführen mit 
d_poppy_matches_2_c <- readRDS(here("output", "cache", "d_poppy_matches_2_c.rds"))

# poppy_entry vorbereiten und nach NAME_1 / NAME_2 aggregieren
poppy_summary_2 <- d_poppy_matches_2_c %>%
  mutate(poppy_entry = paste(District, " (", Province, ")", sep = "")) %>%
  group_by(NAME_1, NAME_2) %>%
  summarise(
    across(all_of(jahr_cols), ~ sum(.x, na.rm = TRUE)),
    poppy_dist = paste(poppy_entry, collapse = ", "),
    .groups = "drop"
  )

# Umbenennen, um Konflikte zu vermeiden
poppy_summary_agg <- poppy_summary_2 %>%
  rename_with(.cols = all_of(jahr_cols), ~ paste0("add_", .x)) %>%
  rename(add_poppy_dist = poppy_dist)

# Join mit Zusatzdaten
d_joined <- d_gadm_joined %>%
  left_join(poppy_summary_agg, by = c("NAME_1", "NAME_2"))

# Jahrgänge zeilenweise korrekt addieren
for (jahr in jahr_cols) {
  add_col <- paste0("add_", jahr)
  d_joined[[jahr]] <- coalesce(d_joined[[jahr]], 0) + coalesce(d_joined[[add_col]], 0)
}


# poppy_dist korrekt kombinieren und Zusatzspalten entfernen
d_gadm_joined_final <- d_joined %>%
  mutate(
    poppy_dist = case_when(
      is.na(add_poppy_dist) ~ poppy_dist,
      is.na(poppy_dist) ~ add_poppy_dist,
      TRUE ~ paste(poppy_dist, add_poppy_dist, sep = ", ")
    )
  ) %>%
  select(-starts_with("add_"))

saveRDS(d_gadm_joined_final, here("output", "cache", "d_gadm_joined_final.rds"))

#wurden alle 
table(d_gadm_joined$NAME_2 %in% poppy_summary_2$NAME_2)
# Leere oder fehlende poppy_dist nach dem Merge
d_gadm_joined_final %>%
  filter(is.na(poppy_dist) | poppy_dist == "") %>%
  nrow()
## UPDATE: nun ist das Ergebnis 0. Alle Distrikte wurden zugeordnet!

# SIND DIE SUMMEN GLEICH GEBLIEBEN?

sum_aggregated_before <- d_gadm_joined %>%
  st_drop_geometry() %>%
  select(all_of(jahr_cols)) %>%
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE))) %>%
  rowSums()

sum_additional <- poppy_summary_2 %>%
  select(all_of(jahr_cols)) %>%
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE))) %>%
  rowSums()

sum_final <- d_gadm_joined_final %>%
  st_drop_geometry() %>%
  select(all_of(jahr_cols)) %>%
  summarise(across(everything(), ~ sum(.x, na.rm = TRUE))) %>%
  rowSums()

sum_expected = sum_additional + sum_aggregated_before

cat("Finale Summe:", sum_final, "\n")
cat(sum_expected)

#SUMME KORREKT!

# wurden alle distrike korrekt gematchet?

nrow(poppy_summary_agg)
nrow(d_gadm_joined %>% 
       left_join(poppy_summary_agg, by = c("NAME_1", "NAME_2")) %>%
       filter(!is.na(add_poppy_dist)))

#Alle 212 Distrikte aus poppy_summary_agg wurden erfolgreich gematcht bei NAME_1 + NAME_2.

## alles ander unten kann ignoriert werden

missing_gadm <- d_gadm_joined_final %>%
  filter(is.na(poppy_dist) | poppy_dist == "") %>%
  select(NAME_1, NAME_2)

# Alle kombinierten Namen im Ursprungsdatensatz
poppy_names <- poppy_summary_2 %>% select(NAME_1, NAME_2)

# Anti-Join: zeigt dir, welche GADM-Namen NICHT in poppy vorkommen
anti_join(missing_gadm, poppy_names, by = c("NAME_1", "NAME_2"))

#sind alle matches aufgegangen?

poppy_keys <- poppy_summary_2 %>% select(NAME_1, NAME_2)
gadm_keys <- d_gadm_joined %>% select(NAME_1, NAME_2)

# Diese Zeilen aus poppy_summary_2 konnten NICHT gejoined werden
library(dplyr)

unmatched_poppy <- anti_join(poppy_keys, gadm_keys, by = c("NAME_1", "NAME_2"))
# 0 obesrvations
#Jeder NAME_1/NAME_2-Eintrag in poppy_summary_2 existiert auch in d_gadm_joined
#Es ist keine Zeile beim Join verloren gegangen
#kann man also ausschließen, später löschen?

##alles weitere in clenup_df_coords_w_province

