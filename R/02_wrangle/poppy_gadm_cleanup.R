#EDIT ich habe hier eigentlich eher gesäubert, in poppy_gadm_join join ich dann

library(glue)
library(dplyr)
library(sf)
library(stringr)
library(tidyr)
library(here)
library(readxl)

#erst will ich ausgeben, welche ich nicht matchen können und eine tabelle erstellen, die ich später in der arbeit als appendix anhängen kann
#mapped_district.y is na

df_coords <- read_csv2(here("output", "district_mapping_with_coords_joined.csv"))

df_no_matching <- df_coords %>% filter(is.na(mapped_district.y))

# Vektor mit "District (Province)"-Format
district_list <- df_no_matching %>%
  mutate(entry = glue("{District} ({Province})")) %>%
  pull(entry) %>%
  paste(collapse = ", ")

# Anzahl der ausgeschlossenen Distrikte
n_excluded <- nrow(df_no_matching)

# Vollständiger Text
glue("
I excluded {n_excluded} districts because I could not find reliable information online 
about which districts in the GADM dataset they correspond to or where exactly they are located. 
This is methodologically acceptable because none of these districts report poppy cultivation. 
Since their area is already considered in the GADM dataset, no land data is lost. 
The excluded districts are: {district_list}.
")

df_coords_excl <- df_coords %>% 
  filter(!is.na(mapped_district.y) & mapped_district.y!= "")

df_coords_excl %>% filter(is.na(mapped_district.y)) %>%
  nrow() #ist 0 also hat jede zeile nun eine zugeordneten Distrik


#säubern der sonderzeichen

clean_names <- function(x) {
  x %>%
    str_replace_all("\xa0", " ") %>%  # ersetzt non-breaking space
    str_squish()                         # entfernt überflüssige Leerzeichen
}

  
#schließlich ist das ziel nur noch eine tabelle mit den gadm distrikten und den poppy werten
#die anderen distriktikte und ihre komplette zeile werden nach mapped_district.y einer Zeile nach Spalte NAME_2 zugeordnet
# alle werte der jahresspalten (2001 bis 2022) werden dann in dieser einen zeile für den GADM distrikt summiert


#### ACHTUNG: HIER MUSSTE ICH NOCHMAL DAS DATASET AUFRÄUMEN

#ich habe jetzt erst bemerkt, dass die poppy zahlen falsch eingelesen wurden
#das möchte ich mit dieser file "reparieren", indem ich die original zahlen neu joine
#dazu nutze ich

d_poppy <- read_excel(here("input", "district_estimates_w_2014-2022.xls"))

#colnames(df_coords_w_province)
#colnames(d_poppy)

jahr_cols <- as.character(2001:2022)

d_poppy_sub <- d_poppy %>%
  select(Province, District, all_of(jahr_cols)) %>%
  rename_with(~ paste0(.x, "_poppy"), all_of(jahr_cols))

# Join durchführen
df_coords_w_province_updated <- df_coords %>%
  left_join(d_poppy_sub, by = c("Province", "District")) %>%
  
  # Alte Jahreswerte durch die neuen ersetzen
  mutate(across(
    all_of(jahr_cols),
    ~ coalesce(get(paste0(cur_column(), "_poppy")), .),
    .names = "{.col}"
  )) %>%
  
  # Die *_poppy-Spalten entfernen
  select(-ends_with("_poppy"))

#händisch distrikte zuordnen, die von koordinatin falsch zugeordnet wurden
#### KOPIE AUS poppy_gadm_join_NEU ####

colnames(df_coords_w_province_updated)

# Ich habe diese Tabelle und möchte codieren, wie die zuordnung (matching) passiert ist.
# Dazu möchte ich neue Spalten erstellen, in denen jeweils eine 1 landet, falls ein bestimmter Fall zutrifft. Ansonsten eine 0.
# Die Fälle:
# A) Wenn in Spalte lat und lon etwas steht (!is.na) ODER wenn in Spalte Kommentar das Wort "QGIS" vorkommt, dann eine 1 in Spalte "coor_match"
# B) 1 in neue Spalte manu_name_match, wenn in Spalte Kommentar folgende Wörter vorkommen: "schreibweise", "name"
# C) 1 in neue Spalte no_match, wenn in Spalte mapped_district.y kein Wert steht
# D) 1 in neue Spalte inve_match, wenn in Spalte Kommentar folgende Wörter enthalten sind: "ehemaligen", "Wurde aus anderem Distrik"; oder in allen anderen Fälle
# das bedeutet ich habe den Ort händisch gematcht

# A: Koordinaten oder QGIS im Kommentar
df_coords_w_province_updated$coor_match <- ifelse(
  !is.na(df_coords_w_province_updated$lat) |
    !is.na(df_coords_w_province_updated$lon) |
    grepl("QGIS", df_coords_w_province_updated$Kommentar, ignore.case = TRUE),
  1, 0
)

# B: Schreibweise- oder Name-Kommentare
df_coords_w_province_updated$manu_name_match <- ifelse(
  grepl("schreibweise|name|nichts gefunden online, nach Namens�hnlichkeit zugeordnet|keine koordinaten",
        df_coords_w_province_updated$Kommentar, ignore.case = TRUE),
  1, 0
)

# C: Kein gemappter Distrikt
df_coords_w_province_updated$no_match <- ifelse(
  is.na(df_coords_w_province_updated$mapped_district.y),
  1, 0
)

# D: Ehemalige oder aus anderem Distrikt
df_coords_w_province_updated$inve_match <- ifelse(
  grepl("ehemaligen|Wurde aus anderem Distrik|Wurde aus anderem Distrik gegr�ndet",
        df_coords_w_province_updated$Kommentar, ignore.case = TRUE),
  1, 0
)

# Ergänzung: Wenn ALLE anderen Spalten 0 sind, dann inve_match = 1
match_matrix <- df_coords_w_province_updated[, c("coor_match", "manu_name_match", "no_match", "inve_match")]
no_match_rows <- rowSums(match_matrix[, c("coor_match", "manu_name_match", "no_match")]) == 0 &
  match_matrix$inve_match == 0

df_coords_w_province_updated$inve_match[no_match_rows] <- 1

#eine zeile händisch korrigieren
df_coords_w_province_updated$coor_match[df_coords_w_province_updated$District == "Miya Neshin"] <- 0


#1 Balkh, Char Bolak: in d_poppy existiert District inselber Provinz namens Chahar Bolak (sehr ähnlich), dieser wurde aber per Koordinaten dem Distrikt Balkh zugeordnet. Das könnte man nochmal überprüfen
## KOORDINATION GEBEN FALSCHEN DISTRIKT AN
## DISTRIK HÄNDSICH ÄNDERN

#2 Balkh, Nahri Shahi: in d_poppy existiert District inselber Provinz namens Nahr-i-Shahi (sehr ähnlich), dieser wurde aber per Koordinaten dem Distrikt Kaldar zugeordnet. Das könnte man nochmal überprüfen
## DIE KOORDINATEN SIND FALSCH #WARUM? KÖNNTE ES HIER EINEN SYSTEMATISCHEN FEHLER GEBEN

#3 Faryab, Khwaja Sabz Posh: d_poppy --> Khwajah Sabz Poshi Wali, zugeordnet zu Maymana (coor_match)
## KOORDINATION GEBEN FALSCHEN DISTRIKT AN

#4 Paktya, Jadran: d_poppy --> Woza Jadran / NO MATCH --> Per Name zu Jadran zuordnen

#5 Samangan      Hazrati Sultan: d_poppy --> Hazrat-i-Sultan / Aybak (coor_match)
## KOORDINATION GEBEN FALSCHEN DISTRIKT AN

#6 Samangan          Royi Du Ab: d_poppy --> Roi-Do-Ab / Khuram Wa Sarbagh (coor_match)
# mein QGIS geht nicht mehr. Hab ich ein strukturelles Problem? 
## gibt es einen weg das rauszufinden, ohne dass ich jeden distrik nochmal nachgucke

#7 Wardak Hisa-i-Awali Bihsud: d_poppy --> Hisah-i-Awal Behsud / Jalrez (coor_match)

#es scheint das in einigen fällen trotz namensähnlichkeit weder lv_2 noch die koordinaten den ähnlichen distrik angegeben haben
#im falle von #7 scheint es mir zB offensichtlich, dass es dieselben distrikte sind, die sich nur in schreibweise unterscheiden

# 7 Ziel-Korrekturen: richtige Namen (nach manueller Prüfung)

districts_to_fix <- c(
  "Chahar Bolak",         # falsch zu "Balkh" zugeordnet
  "Nahr-i-Shahi",         # falsch zu "Kaldar" zugeordnet
  "Khwajah Sabz Poshi Wali", # falsch zu "Maymana"
  "Woza Jadran",          # nicht zugeordnet
  "Hazrat-i-Sultan",      # falsch zu "Aybak"
  "Roi-Do-Ab",            # falsch zu "Khuram Wa Sarbagh"
  "Hisah-i-Awal Behsud",  # falsch zu "Jalrez"
  "Sharan" 
  )

new_districts <- c(
  "Char Bolak",
  "Nahri Shahi",
  "Khwaja Sabz Posh",
  "Jadran",
  "Hazrati Sultan",
  "Royi Du Ab",
  "Hisa-i-Awali Bihsud",
  "Sharan"
)

new_provinces <- c(
  "Balkh",
  "Balkh",
  "Faryab",
  "Paktya",
  "Samangan",
  "Samangan",
  "Wardak",
  "Paktika"
)

# Loop mit Matching-Flags
for (i in seq_along(districts_to_fix)) {
  row_index <- which(df_coords_w_province_updated$District == districts_to_fix[i])
  
  df_coords_w_province_updated$mapped_district.y[row_index] <- new_districts[i]
  df_coords_w_province_updated$mapped_province.y[row_index] <- new_provinces[i]
  
  df_coords_w_province_updated$manu_name_match[row_index] <- 0
  df_coords_w_province_updated$coor_match[row_index] <- 0
  df_coords_w_province_updated$no_match[row_index] <- 0
  df_coords_w_province_updated$inve_match[row_index] <- 1
}


df_coords_w_province_updated %>%
  filter(District %in% districts_to_fix) %>%
  select(District, mapped_district.y, mapped_province.y, manu_name_match, coor_match, inve_match, no_match)

#hat gekklappt




# Überprüfen, wie viele 1en pro Zeile vorkommen:
match_matrix <- df_coords_w_province_updated[, c("coor_match", "manu_name_match", "no_match", "inve_match")]
row_sums <- rowSums(match_matrix)

# Alle Zeilen, die keinem Typ zugeordnet wurden (nur 0en):
table(row_sums == 0)  # sollte FALSE sein

# Alle Zeilen mit mehreren Matches (mehr als 1 mal 1):
table(row_sums > 1)   # sollte ebenfalls FALSE sein

no_match_rows <- which(row_sums == 0)
df_no_match_id <- df_coords_w_province_updated[no_match_rows, c("District", "Kommentar", "lat", "lon", "mapped_district.y", 
                                                                "coor_match", "manu_name_match", "no_match", "inve_match")]

multi_match_rows <- which(row_sums > 1)
df_coords_w_province_updated[multi_match_rows, c("District", "Kommentar", "lat", "lon", "mapped_district.y", 
                                                 "coor_match", "manu_name_match", "no_match", "inve_match")]


### Mir sind im Poppy Datensatz Informationen in den Jahresspalten wie
### "Part of" und dann eine Provinz aufgefallen
### diese möchte ich als NA ausgeben, damit sie nicht die Aggregation stören

# Anzahl der "Part of"-Zellen
partof_count <- df_coords_w_province_updated %>%
  summarise(across(
    all_of(jahr_cols),
    ~ sum(str_detect(tolower(.), "part of"), na.rm = TRUE)
  )) %>%
  rowSums()

print(partof_count)

df_coords_w_province_cleaned <- df_coords_w_province_updated %>%
  mutate(across(all_of(jahr_cols), ~ {
    case_when(
      is.na(.) | . == "-" | . == "" ~ 0,
      str_detect(., "part of") ~ NA_real_,
      str_detect(., "^[0-9]+([.,][0-9]+)?$") ~ as.numeric(str_replace_all(., ",", ".")),
      TRUE ~ NA_real_
    )
  }))


# Anwenden auf mapped_district.y, weil in der spalte viele von den fehlern waren
## ich mein das schon mal gemacht zu haben aber ich weiß nicht mehr wo 
### doppelt hält besser?
df_coords_w_province_cleaned <- df_coords_w_province_cleaned %>%
  mutate(mapped_district.y = clean_names(mapped_district.y))

# okay, jetzt ist ein fehler beim joinen noch, dass 4 distrikte keine provinz haben
#Chapa Dara
#Charkh
#Kohistan
#Tirin Kot

#und ein distrikt hat weder name_2 noch name_1
#ah das sind die distrikte, die ich nicht zuordnen kann, aber die auch keine poppy daten haben und desewgen zu vernachlässigen sind
#die wollte ich eh ausschließen bzw die sollten keinen unterschied machen

#die anderen vier würde ich jetzt händisch den distrikt hinzufügen

df_coords_w_province_cleaned <- df_coords_w_province_cleaned %>%
  mutate(mapped_province.y = case_when(
    is.na(mapped_province.y) & mapped_district.y == "Chapa Dara" ~ "Kunar",     # manuell aus d_gadm zugeordnet
    is.na(mapped_province.y) & mapped_district.y == "Charkh"     ~ "Logar",     # manuell aus d_gadm zugeordnet
    is.na(mapped_province.y) & mapped_district.y == "Kohistan"   ~ "Kapisa",    # manuell aus d_gadm zugeordnet
    is.na(mapped_province.y) & mapped_district.y == "Tirin Kot"  ~ "Uruzgan",   # manuell aus d_gadm zugeordnet
    TRUE ~ mapped_province.y
  ))

#SPEICHERN NICHT VERGESSEN 

saveRDS(df_coords_w_province_cleaned, here("output", "cache", "df_coords_w_province_cleaned.rds"))


# Long-Format, um einzelne Zellen zu prüfen
problematic_values <- df_coords_w_province_updated %>%
  select(District, Province, all_of(jahr_cols)) %>%
  pivot_longer(cols = all_of(jahr_cols), names_to = "year", values_to = "value") %>%
  filter(
    !is.na(value),  # leere Zellen ignorieren
    !value %in% c("-"),  # gültige Nullwerte separat behandelt
    !str_detect(value, "^[0-9]+([.,][0-9]+)?$")  # kein gültiger Zahlenwert
  )

# Zeige Ergebnis
print(problematic_values)

#kontrollieren welche zellen noch NAs haben

broken_dist <- df_coords_w_province_cleaned %>%
  mutate(na_count = rowSums(is.na(across(all_of(jahr_cols))))) %>%
  select(District, Province, na_count) %>%
  arrange(desc(na_count)) %>%
  filter(na_count > 0)

broken_dist
#Ali Khail hat einfach von Anfang an leere Zellen in den Jahren 2001-2016
#"Nesh *" hat für 2022 keinen Wert, sollte eigentlich auch 0 sein 
### Ghormach, Delaram und Marja haben "Part of" Zellen ####

#### schaue in poppy_gadm_join_NEU für den finalen join der datensätze
