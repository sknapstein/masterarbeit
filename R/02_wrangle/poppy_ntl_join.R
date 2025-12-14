library(here)
library(dplyr)
library(sf)


#hier ntl daten mit poppy daten kombinieren
#poppy daten: 
d_gadm_joined_final <- readRDS(here("output", "cache", "d_gadm_joined_final.rds"))
                               
#ntl daten: sf_ntl_annu_final
# ich hab die datei als output gespeichert um immer wieder neues berechnen zu vermeiden
sf_ntl_annu_final <- readRDS(here("output", "cache", "sf_ntl_annu_final.rds"))


# Sicherstellen, dass wir keine Duplikate produzieren
# Temporär die Kombination erzeugen
d_gadm_joined_final <- d_gadm_joined_final %>%
  mutate(join_key = paste(NAME_1, NAME_2, sep = "_"))



sf_ntl_annu_final <- sf_ntl_annu_final %>%
  mutate(join_key = paste(NAME_1, NAME_2, sep = "_"))

# Mergen (geometry erstmal weglassen, um Konflikte zu vermeiden)
ntl_poppy <- left_join(
  d_gadm_joined_final %>% select(-geometry),
  sf_ntl_annu_final %>% 
    st_drop_geometry() %>% 
    select(join_key, starts_with("NTL_")),
  by = "join_key"
)

#### EDIT: Ich möchte noch arable land usw hier einfügen
library(readxl)
library(writexl)
library(sf)
library(dplyr)
library(stringr)



arable_land_dist <- read_excel(here("input", "AFG-gmia_arable land.xls"),, sheet = 2)

ntl_poppy_no_geom <- as.data.frame(ntl_poppy)

clean_name <- function(x) {
  x %>%
    str_to_lower() %>%                  # alles klein
    str_replace_all("[^a-z0-9 ]", " ") %>%  # Sonderzeichen entfernen
    str_replace_all("\\s+", " ") %>%    # Mehrfach-Leerzeichen zu einem
    str_trim() %>%                      # Trim Leerzeichen vorne/hinten
    str_replace_all("\\bcity\\b", "") %>%   # Wort 'city' entfernen
    str_trim()
}

ntl_clean <- ntl_poppy %>%
  as.data.frame() %>%
  mutate(NAME_2_clean = clean_name(NAME_2))

arable_clean <- arable_land_dist %>%
  mutate(District_clean = clean_name(District)) 

# 1. perfect matching

poppy_arable <- ntl_clean %>%
  inner_join(
    arable_clean,
    by = c("NAME_2_clean" = "District_clean", "NAME_1" = "Province")
  ) %>%
  mutate(match_type = "perfect")


missing_dist_arable <- ntl_clean %>%
  anti_join(
    arable_clean,
    by = c("NAME_2_clean" = "District_clean", "NAME_1" = "Province")  
    )

# 2. lv1 matching

fuzzy_matches <- missing_dist_arable %>%
  inner_join(arable_clean, relationship = "many-to-many", by = c("NAME_1" = "Province")) %>% 
  mutate(
    lv_dist = stringdist::stringdist(NAME_2_clean, District_clean, method = "lv")
  ) %>%
  filter(lv_dist <= 1) %>%                   # nur Matches mit Distanz <= 1
  group_by(NAME_1, NAME_2_clean) %>%
  slice_min(lv_dist, n = 1) %>%              # besten Kandidaten behalten
  ungroup() %>%
  mutate(match_type = "fuzzy_lv1")

# Check: wie viele der 89 fehlenden Distrikte wurden jetzt zugeordnet?
nrow(fuzzy_matches)
#34

# Rest nach Distanz 1 ermitteln
still_missing <- missing_dist_arable %>%
  anti_join(fuzzy_matches, by = c("NAME_1", "NAME_2_clean"))

# Fuzzy Matches Distanz <= 2 für die übrig gebliebenen
fuzzy_matches_2 <- still_missing %>%
  inner_join(arable_clean, relationship = "many-to-many", by = c("NAME_1" = "Province")) %>%
  mutate(lv_dist = stringdist::stringdist(NAME_2_clean, District_clean, method = "lv")) %>%
  filter(lv_dist <= 2) %>%
  group_by(NAME_1, NAME_2_clean) %>%
  slice_min(lv_dist, n = 1) %>%
  ungroup() %>%
  mutate(match_type = "fuzzy_lv2")

nrow(fuzzy_matches_2)
#13

# Alle Matches sammeln (exakt + fuzzy 1 + fuzzy 2)
matched_all <- bind_rows(
  poppy_arable %>% select(NAME_1, NAME_2_clean),
  fuzzy_matches %>% select(NAME_1, NAME_2_clean),
  fuzzy_matches_2 %>% select(NAME_1, NAME_2_clean)
)

# Verbleibende Distrikte ermitteln
still_missing_final <- ntl_clean %>%
  anti_join(matched_all, by = c("NAME_1", "NAME_2_clean"))

# Anzahl checken
nrow(still_missing_final)  # sollte 42 sein

# DataFrame speichern um manuell auszufüllen
write_xlsx(still_missing_final, here("input", "missing_arable_matches.xlsx"))

arable_manu_matches <- read_excel(here("input", "missing_arable_matches_edit.xlsx"))
arable_manu_matches <- arable_manu_matches %>%
  left_join(
    arable_clean %>% select(District, `Area equipped for irrigation (ha)`),
    by = c("District" = "District")
  ) 


#die geoinfos rauskriegen um die dfs zusammenzuführen
for (df_name in c("poppy_arable", "fuzzy_matches", "fuzzy_matches_2", "arable_manu_matches")) {
  tmp <- get(df_name)
  if ("geometry" %in% names(tmp)) {
    tmp$geometry <- NULL
    assign(df_name, tmp)
  }
}

#irgendwie ist der verloren geganen also nochmal
poppy_arable$match_type <- "perfect"

ntl_poppy_arable <- bind_rows(
  poppy_arable,
  fuzzy_matches,
  fuzzy_matches_2,
  arable_manu_matches
)

# matching doc erstellen
matching_doc_arable <- ntl_poppy_arable %>%
  select(NAME_1, NAME_2, District, match_type, comment, `Area equipped for irrigation (ha)`)
#man könnte noch einfach die gematchten provinzen angeben
#speichern
write.csv(matching_doc_arable, here("output", "arable_matching_doc.csv"))


# Abspeichern
# hier muss noch die richtige datei abgespeichert werden
# davor aufräumen in dem dataframe, da gibts zu
ntl_poppy_arable <- ntl_poppy_arable %>%
  select(-c(NAME_2_clean, District_clean, lv_dist, comment))

#jetzt relative poppy anbau spalten einführen

add_poppy_per_arable <- function(df, year_cols, arable_col = "Area equipped for irrigation (ha)") {
  df <- df %>%
    mutate(across(
      all_of(year_cols),
      ~ .x / .data[[arable_col]],
      .names = "{.col}_per_arable_ha"
    ))
  return(df)
}

# Jahres-Spalten bestimmen
year_cols <- as.character(2020:2022)

# Neue Spalten berechnen
ntl_poppy_arable <- add_poppy_per_arable(
  ntl_poppy_arable,
  year_cols,
  arable_col = "Area equipped for irrigation (ha)"
)

# Kontrolle: neue Spalten
names(ntl_poppy_arable)[grepl("per_arable", names(ntl_poppy_arable))]


saveRDS(ntl_poppy_arable, here("output", "cache", "ntl_poppy_arable.rds"))








saveRDS(ntl_poppy, file = here::here("output", "cache", "ntl_poppy.rds"))

ntl_poppy <- readRDS(here("output", "cache", "ntl_poppy.rds"))

ntl_poppy_arable <- readRDS(here("output", "cache", "ntl_poppy_arable.rds"))


# Optional: Geometry-Spalte wieder anhängen (aus dem ursprünglichen d_gadm_joined_final)
ntl_poppy <- ntl_poppy %>%
  mutate(geometry = d_gadm_joined_final$geometry)


###### Damit cutoffs testen

library(dplyr)
library(ggplot2)

# 1️⃣ Überblick über die Verteilung von 2020_per_arable_ha
summary(ntl_poppy_arable$`2020_per_arable_ha`)

# threshold

sum(ntl_poppy_arable$`2022_per_arable_ha` < 0.16, na.rm = TRUE)




# Histogramm zur Orientierung
ggplot(ntl_poppy_arable, aes(x = `2020_per_arable_ha`)) +
  geom_histogram(bins = 30, fill = "skyblue", color = "white") +
  labs(
    title = "Distribution of poppy cultivation per arable ha (2020)",
    x = "Poppy per arable ha (2020)",
    y = "Number of districts"
  ) +
  theme_minimal()

# 2️⃣ Quartile (für potenzielle Cutoffs)
quantile(ntl_poppy_arable$`2020_per_arable_ha`, probs = c(0, 0.25, 0.5, 0.75, 1), na.rm = TRUE)

# 3️⃣ Testweise verschiedene Cutoffs definieren
cutoffs <- c(0, 0.05, 0.1, 0.13, 0.16, 0.2)

# Für jeden Cutoff berechnen, wie viele Distrikte "treated" wären
cutoff_stats <- tibble(cutoff = cutoffs) %>%
  rowwise() %>%
  mutate(
    treated_n = sum(ntl_poppy_arable$`2020_per_arable_ha` > cutoff, na.rm = TRUE),
    treated_share = mean(ntl_poppy_arable$`2020_per_arable_ha` > cutoff, na.rm = TRUE)
  )

print(cutoff_stats)
