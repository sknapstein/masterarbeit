library(dplyr)
library(here)
library(stringr)
library(stringdist)
library(writexl)
library(readxl)
library(sf)
library(purrr)
library(tidyr)


df_tali_cont <- read.csv(here("input", "taliban_control.csv"))

head(df_tali_cont)
# okay kurze erklärung
# Value scheint wohl der Kontrollstatus zu sein
# 4 = Government controlled (August 8 '21)
# 3 = Contested (August 8 '21)
# 2 = Taliban controlled since May 1
# 1 = Taliban controlled since April 8

# die kacke muss ich jetzt wieder matchen
# diesmal aber alles in einem r Skript
# 1) ich könnte zuerst wieder 1zu1 matchen
# 2) fuzzy matchen
# irgrndwie muss mir doch mein bereits gematchtes datenset weiterhelfen, oder?

doubles <- df_tali_cont %>%
  group_by(Column.1) %>%
  filter(n() > 1, n_distinct(Value, na.rm = TRUE) > 1) %>% # nur unterschiedliche values sind methodisch problematisch (solange allen distrikten ein value zugeordnet wird)
  arrange(Column.1)

head(doubles)
# 26 zeilen ohne filter für unterschiedliche values
# mit filter sind es nur noch 6 einträge

# meine idee wäre sie händisch per interaktiver karte und gadm kart zuzuordnen

tali_manu_mapp <- tibble(
  ID = doubles$ID,
  mapped_district = c("Fayz abad", "Fayzabad", "Jani Khel", "Jani Khel", "Khogyani", "Jaghatu", "Musa Khel", "Musa Qala", "Qarabagh", "Qarabagh"),
  mapped_province = c("Jawzjan", "Badakhshan", "Paktya", "Paktika", "Nangarhar", "Ghazni", "Khost", "Hilmand", "Kabul", "Ghazni"),
  manu_name_match = 1
)


# jetzt das ganze in df_tali_cont einbauen und in einer spalte dokumentieren wie gemtacht wurde

df_tali_cont <- df_tali_cont %>%
  left_join(tali_manu_mapp, by = "ID")

#erstmal bereinigen

df_tali_cont <- df_tali_cont %>%
  mutate(
    Column.1 = str_replace_all(Column.1, "\n", ""),
    Column.1_std = Column.1 %>%
      tolower() %>%
      str_trim() %>%
      str_replace_all("[^a-z0-9 ]", "")
  )

# okay jetzt einen code schreiben der direkt mehrere schritte macht
# zuerst einmal nichts machen für die zeilen die bereits !is.na(mapped_district)
# dann mapped_district aus d_gadm NAME_2 holen wenn NAME_2_std mit Coloumn.1_std identisch ist




# Schritt 1: GADM ohne Duplikate vorbereiten
d_gadm_unique <- d_gadm %>%
  st_drop_geometry() %>%
  count(NAME_2_std) %>%
  filter(n == 1) %>%
  select(NAME_2_std) %>%
  left_join(st_drop_geometry(d_gadm), by = "NAME_2_std") %>%
  select(NAME_2_std, NAME_2, NAME_1)

# Schritt 2: df_tali_cont automatisch matchen, nur wo mapped_district noch NA ist
df_tali_cont <- df_tali_cont %>%
  left_join(
    d_gadm_unique,
    by = c("Column.1_std" = "NAME_2_std")
  ) %>%
  mutate(
    mapped_district = if_else(is.na(mapped_district), NAME_2, mapped_district),
    mapped_province = if_else(is.na(mapped_province), NAME_1, mapped_province),
    manu_name_match = if_else(is.na(manu_name_match) & !is.na(NAME_2), 0L, manu_name_match),
    perf_match = if_else(!is.na(NAME_2), 1L, NA_integer_)
  ) %>%
  select(-NAME_2, -NAME_1)  # optional: aufräumen


sum(df_tali_cont$perf_match == 1, na.rm = TRUE)
# Es wurden 186 Distrikte mit dem gleichen Namen gefunden und gematcht

# Die beiden Doubles Kohistand wurden hier durch den Double-Ausschluss nicht gematcht.
# Dies muss ich nachholen, weil sie Levenstein nachher sonst falsch matcht.

## IDEE FÜR DAS NÄCHSTE MATCHING: ZUERST LV_1 UND DANN MIT ÜBRIGEN LV_2 MATCHEN UM GENAUIGKEIT ZU ERHÖHEN

#1708 Kohistan, Faryab
#2910 Kohistan, Kapisa

df_tali_cont <- df_tali_cont %>%
  mutate(
    mapped_district = case_when(
      ID == 1708 ~ "Kohistan",
      ID == 2910 ~ "Kohistan",
      TRUE ~ mapped_district
    ),
    mapped_province = case_when(
      ID == 1708 ~ "Faryab",
      ID == 2910 ~ "Kapisa",
      TRUE ~ mapped_province
    ),
    perf_match = case_when(
      ID %in% c(1708, 2910) ~ 1,
      TRUE ~ perf_match
    )
  )


# da beide die gleiche Value haben ist es irrelevant, welche ich welchem Kohistan zuordne.

sum(df_tali_cont$perf_match == 1, na.rm = TRUE)
# jetzt sind es 188

# zweiter code genauso anfangen: nichts machen wenn mapped_district beleget
# ansonsten mit levenstein methode und 2 abänderungen NAME_2_std mit Coloumn.1_std vergleichen und zuordnen, 
# bei richtiger zuordnung NAME_2 aus d_gadm in mapped_district schreiben

# vorbereiten: vektor aller möglichen Zielnamen
name_candidates <- d_gadm_unique$NAME_2_std
name_lookup <- d_gadm_unique %>%
  select(NAME_2_std, NAME_2)

# funktion zum besten match mit max distanz = 2
find_best_match <- function(name) {
  dists <- stringdist::stringdist(name, name_candidates, method = "lv")
  if (min(dists, na.rm = TRUE) <= 2) {
    match_name <- name_candidates[which.min(dists)]
    return(match_name)
  } else {
    return(NA_character_)
  }
}

# anwenden nur auf zeilen ohne mapped_district
df_tali_cont <- df_tali_cont %>%
  mutate(
    name_match_lv = if_else(
      is.na(mapped_district),
      sapply(Column.1_std, find_best_match),
      NA_character_
    )
  ) %>%
  left_join(name_lookup, by = c("name_match_lv" = "NAME_2_std")) %>%
  mutate(
    mapped_district = if_else(is.na(mapped_district), NAME_2, mapped_district),
    lv_2_match = if_else(!is.na(name_match_lv), 1L, NA_integer_)
  ) %>%
  select(-NAME_2, -name_match_lv)

sum(df_tali_cont$lv_2_match == 1, na.rm = TRUE)
#125 matches gab es aufgrund der levenstein methode mit distanz 2

sum(!is.na(df_tali_cont$mapped_district))
# insgesamt 319 gematcht bereits

sum(is.na(df_tali_cont$mapped_district))
#fehlen noch 102

#idee, mit levenstein methode und altem matching arbeiten

# 1. matching_doc bereinigen
matching_doc_clean <- matching_doc %>%
  mutate(
    District_clean = District %>%
      str_remove(regex("provincial center", ignore_case = TRUE)) %>%
      str_squish() %>%
      tolower() %>%
      str_replace_all("[^a-z0-9]", "")
  )

# 2. df_tali_cont vorbereiten (nur nicht gematchte)
df_needs_matching <- df_tali_cont %>%
  filter(is.na(mapped_district)) %>%
  mutate(Column.1_std_clean = str_replace_all(Column.1_std, " ", ""))

# fuzzy matching mit id verknüpfung
matches <- purrr::map2_dfr(
  df_needs_matching$Column.1_std_clean,
  df_needs_matching$ID,
  ~ {
    dists <- stringdist(.x, matching_doc_clean$District_clean, method = "lv")
    min_dist <- min(dists, na.rm = TRUE)
    
    if (min_dist <= 2) {
      idx <- which.min(dists)
      tibble(
        ID = .y,
        original_column = .x,
        matched_against = matching_doc_clean$District_clean[idx],
        mapped_district = matching_doc_clean$mapped_NAME_2[idx],
        mapped_province = matching_doc_clean$mapped_NAME_1[idx],
        lv_2_doc_match = 1L,
        distance = min_dist
      )
    } else {
      tibble(
        ID = .y,
        original_column = .x,
        matched_against = NA_character_,
        mapped_district = NA_character_,
        mapped_province = NA_character_,
        lv_2_doc_match = NA_integer_,
        distance = NA_real_
      )
    }
  }
)

# überprüfen
match_preview <- df_needs_matching %>%
  select(ID, Column.1) %>%
  left_join(matches, by = "ID") %>%
  filter(!is.na(mapped_district)) %>%
  arrange(distance)

#View(match_preview)
# unten wird ein distrik korrigiert

# Falls inve_match in df_tali_cont noch nicht existiert, hier initialisieren:
if (!"inve_match" %in% names(df_tali_cont)) {
  df_tali_cont <- df_tali_cont %>% mutate(inve_match = NA_integer_)
}
if (!"lv_2_doc_match" %in% names(df_tali_cont)) {
  df_tali_cont <- df_tali_cont %>% mutate(lv_2_doc_match = NA_integer_)
}

# Optional: nur benötigte Spalten extrahieren
matches_minimal <- matches %>%
  select(ID, mapped_district, mapped_province, lv_2_doc_match)

# Join + überschreiben der relevanten Spalten
df_tali_cont <- df_tali_cont %>%
  left_join(matches_minimal, by = "ID", suffix = c("", ".match")) %>%
  mutate(
    mapped_district = coalesce(mapped_district.match, mapped_district),
    mapped_province = coalesce(mapped_province.match, mapped_province),
    lv_2_doc_match = coalesce(lv_2_doc_match.match, lv_2_doc_match)
  ) %>%
  select(-ends_with(".match"))

#einen distrik korrigieren (1401)
# & zwei no-matches aus matching_doc korrigieren

manual_fix <- tibble::tibble(
  ID = c(1401, 304, 2004),
  mapped_district = c("Khost (Matun)", "Chaharikar", "Khulm"),
  mapped_province = c("Khost", "Parwan", "Balkh"),
  inve_match = rep(1L, 3),
  lv_2_doc_match = rep(0L, 3)
)
df_tali_cont <- df_tali_cont %>%
  rows_update(manual_fix, by = "ID")
sum(df_tali_cont$lv_2_doc_match == 1, na.rm = TRUE)
# 63 distrikte wurden auf diese weise gematcht

sum(is.na(df_tali_cont$mapped_district))
# achtung, jetzt sind nur noch 36 übrig 

manual_matches <- df_tali_cont %>%
  filter(is.na(mapped_district)) %>%
  select(ID, Column.1, Value) %>%
  mutate(
    mapped_district = NA_character_,
    mapped_province = NA_character_,
    inve_match = NA_integer_
  )

# das einfachste ist wohl das in excel zu tun

write_xlsx(manual_matches, here( "output", "manual_matches.xlsx"))

# die manuell gematchten distrikte finden sich in 

manual_matches <- read_excel(here( "input", "manual_matches_edit.xlsx"))
manual_matches <- manual_matches %>%
  mutate(
    inve_match = replace_na(inve_match, 0),
    no_match = replace_na(no_match, 0),
    manu_name_match = replace_na(manu_name_match, 0)
  )

# jetzt eider mit df_tali_cont mergen

df_tali_cont <- df_tali_cont %>%
  left_join(
    manual_matches %>%
      select(ID, mapped_district, mapped_province, inve_match, manu_name_match),
    by = "ID",
    suffix = c("", ".manual")
  ) %>%
  mutate(
    mapped_district = coalesce(mapped_district.manual, mapped_district),
    mapped_province = coalesce(mapped_province.manual, mapped_province),
    manu_name_match = coalesce(manu_name_match.manual, manu_name_match),
    inve_match = if_else(!is.na(inve_match), 1L, 0L)  # <- HIER!
  ) %>%
  select(-ends_with(".manual"))

# 2 districts sind irgendwie durch die lappen gegangen, war no match bei poppy matching
# mapped_district Aybak und province Samangan
# und die doubles noch dokumentieren mit 1 bei inve_match
df_tali_cont <- df_tali_cont %>%
  mutate(
    mapped_district = case_when(
      ID == 2004 ~ "Aybak",
      ID == 304 ~ "Jabalussaraj",
      TRUE ~ mapped_district
    ),
    mapped_province = case_when(
      ID == 2004 ~ "Samangan",
      ID == 304 ~ "Parwan",
      TRUE ~ mapped_province
    ),
    inve_match = case_when(
      ID %in% c(2004, 304, 1102, 1405, 608, 3009) ~ 1L,
      TRUE ~ inve_match
    )
  )

df_tali_cont %>% filter(is.na(mapped_district)) %>%
  nrow()
# =0 --> ALLE ZEILEN GEMATCHT! WUHU

colnames(df_tali_cont)

# hab nochmal alle perf_match zuordnungen untersucht und diese korrekturen vorgenommen

# Liste aller IDs, die manuell gematcht/korrigiert wurden
manual_ids <- c(
  112, 805, 806, 1705, 623, 803, 1104, 1506, 2912, 1709, 2401,
  2115, 1716, 2405, 2611, 807, 1001, 1714, 1718, 1601, 3301, 2716
)

# Mapping-Daten für Distrikte und Provinzen
manual_mapping <- tibble::tibble(
  ID = manual_ids,
  mapped_district = c(
    "Kalakan", "Panjsher", "Panjsher", "Jurm", NA, "Hisa-I-Duwum Panjsher",
    "Jaghatu", "Chapa Dara", "Andkhoy", "Ragh", "Day Kundi", "Kishindih", "Baharak", "Gizab",
    "Arghandab", NA, "Bamyan City", "Ragh", "Jurm", "Wama", "Farah City", "Reg"
  ),
  mapped_province = c(
    "Kabul", "Panjshir", "Panjshir", "Badakhshan", "Nangarhar", "Panjshir",
    "Ghazni", "Kunar", "Faryab", "Badakhshan", "Daykundi", "Balkh", "Badakhshan", "Daykundi",
    "Zabul", "Panjshir", "Bamyan", "Badakhshan", "Badakhshan", "Nuristan", "Farah", "Kandahar"
  )
)

# Anwenden auf df_tali_cont
df_tali_cont <- df_tali_cont %>%
  left_join(manual_mapping, by = "ID", suffix = c("", ".manual")) %>%
  mutate(
    mapped_district = coalesce(mapped_district.manual, mapped_district),
    mapped_province = coalesce(mapped_province.manual, mapped_province),
    inve_match = if_else(ID %in% manual_ids, 1L, inve_match),
    perf_match = if_else(ID %in% manual_ids, NA_integer_, perf_match),
    lv_2_match = if_else(ID %in% manual_ids, NA_integer_, lv_2_match),
    lv_2_doc_match = if_else(ID %in% manual_ids, NA_integer_, lv_2_doc_match),
    manu_name_match = if_else(ID %in% manual_ids, NA_integer_, manu_name_match)
  ) %>%
  select(-mapped_district.manual, -mapped_province.manual)


# entferne unnötige spalten
df_tali_cont <- df_tali_cont %>%
  select(-Spelling.EN, -Column.1.1, -Spelling.EN.1, -Column.1.2, -Spelling.EN.2)

#dokumentation aufräumen

match_cols <- c("manu_name_match", "perf_match", "lv_2_match", "lv_2_doc_match", "inve_match")


df_tali_cont <- df_tali_cont %>%
  mutate(across(all_of(match_cols), ~replace_na(., 0L)))

uncoded_ids <- df_tali_cont %>%
  rowwise() %>%
  mutate(match_sum = sum(c_across(all_of(match_cols)))) %>%
  ungroup() %>%
  filter(match_sum != 1) %>%
  select(ID, Column.1, mapped_district, mapped_province, all_of(match_cols), match_sum) %>%
  pull(ID)

# ich vermute dass es viele aus dem händischen matching sind

manual_matches_ids <- manual_matches %>%
  pull(ID)

length(intersect(uncoded_ids, manual_matches_ids)) /length(uncoded_ids)*100
#Die stimmen nur zu 87,87% überein weil manche mehrere 1 haben
#ALso müssen wir die einfach mit inve_matching codieren


sev_match_ids <- df_tali_cont %>%
  rowwise() %>%
  mutate(match_sum = sum(c_across(all_of(match_cols)))) %>%
  ungroup() %>%
  filter(match_sum > 1) %>%
  pull(ID)
  
doubles_ids <- doubles %>%
  pull(ID)

length(intersect(sev_match_ids, doubles_ids)) /length(sev_match_ids)*100
### 100% --> Das heißt, die zu viele codierungen haben sind aus den doubles
### die ich manuell gematcht habe
### das korrigiere ich händisch

df_tali_cont <- df_tali_cont %>%
  mutate(
    perf_match = if_else(ID %in% sev_match_ids, 0L, perf_match),
    manu_name_match = if_else(ID %in% sev_match_ids, 0L, manu_name_match)
  )

## hat geklappt

## noch die 0 zeilen korrigieren

uncoded_ids <- df_tali_cont %>%
  rowwise() %>%
  mutate(match_sum = sum(c_across(all_of(match_cols)))) %>%
  ungroup() %>%
  filter(match_sum != 1) %>%
  select(ID, Column.1, mapped_district, mapped_province, all_of(match_cols), match_sum) %>%
  pull(ID)


df_tali_cont <- df_tali_cont %>%
  mutate(
    inve_match = replace_na(inve_match, 0L),
    inve_match = if_else(ID %in% as.numeric(uncoded_ids), 1L, inve_match)
  )

df_tali_cont %>%
  # NA zu 0 für die Zählung
  rowwise() %>%
  mutate(match_sum = sum(c_across(all_of(match_cols)))) %>%
  ungroup() %>%
  filter(match_sum != 1) %>%
  nrow()
#### ist 0, das heißt alle distrikte sind auch codiert *_*


######
# okay jetzt muss ich das nur noch zu einem neuen datensatz mit gadm machen und diesen dann mit VIIRS verbinden,
# um damit zu arbeiten

#ich will erstmal überprüfen ob alle Distrikte nur anhand des Distrikts zuzuordnen sind, weil ich nicht bei allen die Provinz habe
# dazu will ich gucken ob die doubles in in den matchings ohne provinz vorkommen 

gadm_doubles <- d_gadm %>%
  group_by(NAME_2) %>%
  filter(n() > 1) %>%
  pull(NAME_2)

dist_wo_prov <- df_tali_cont %>%
  filter(is.na(mapped_province)) %>%
  pull(mapped_district)

intersect(gadm_doubles, dist_wo_prov)

# apparently waren Value Werte nicht numerisch
df_tali_cont <- df_tali_cont %>%
  mutate(Value = as.numeric(Value))

# Es gibt einen NA Wert, das ist okay. Denn dieser war vorher "Null", als quasi NA

# Schritt 1: poppy_entry mit Distrikt (und optional Provinz)
df_tali_agg <- df_tali_cont %>%
  mutate(
    tali_entry = Column.1
    ) %>%
  group_by(mapped_district, mapped_province) %>%
  summarise(
    tali_value = mean(Value, na.rm = TRUE),
    tali_dist = paste(tali_entry, collapse = ", "),
    tali_valu = paste(Value, collapse = ", "),
    n_unique_values = n_distinct(Value),
    .groups = "drop"
  )

# Schritt 2: Warnung, wenn mehrere unterschiedliche Werte zusammengefasst wurden
df_warnungen <- df_tali_agg %>%
  filter(n_unique_values > 1)

if (nrow(df_warnungen) > 0) {
  message("Achtung: In folgenden GADM-Distrikten wurden mehrere verschiedene Werte zusammengefasst:")
  print(df_warnungen %>% select(mapped_district, mapped_province, tali_valu))
}

# 1. Nur Distrikt-zuordnung (ohne Provinz)
df_tali_dist_only <- df_tali_agg %>%
  filter(is.na(mapped_province))

d_gadm_tali <- d_gadm %>%
  left_join(df_tali_dist_only, by = c("NAME_2" = "mapped_district"))

# 2. Distrikt + Provinz – nur für die, bei denen noch keine tali_*-Werte vorhanden sind
df_tali_full <- df_tali_agg %>%
  filter(!is.na(mapped_province))

# zweiter Join – Ergebnis wird "_y"-Suffix tragen
d_gadm_tali <- d_gadm_tali %>%
  left_join(df_tali_full, by = c("NAME_2" = "mapped_district", "NAME_1" = "mapped_province"))

# 3. Spalten sinnvoll zusammenführen (wenn _x NA, dann _y verwenden)
d_gadm_tali <- d_gadm_tali %>%
  mutate(
    tali_value = coalesce(tali_value.x, tali_value.y),
    tali_dist = coalesce(tali_dist.x, tali_dist.y),
    tali_valu = coalesce(tali_valu.x, tali_valu.y)
  ) %>%
  select(-ends_with(".x"), -ends_with(".y"))  # alte Spalten entfernen

d_gadm_tali %>%
  filter(is.na(tali_dist)) %>%
  nrow()
# 11. Heißt 11 distrikte wurden nicht zugeordnet  
# die muss ich noch richtig zuordnen
# EDIT es sind nur noch 6

d_gadm_tali %>%
  filter(is.na(tali_value)) %>%
  select(NAME_2, geometry, NAME_1_std, tali_value, tali_valu, tali_dist) %>%
  head()

# 10 GADM-Distrikte wurde kein Tali-Distrik zugeordnet, und haben somit auch kein Value (keine Einordnung der Kontrolle)
# ich versuche die Distrikte per Blick auf die beiden Karten händisch zuzuordnen
# hier folgte jetzt eine zuordnung zu distrikten, die größer sind als in GADM, un den Distrik einschließen
# deswegen kann value von value_district übernommen werden 
#NAME_2 NAME_1_std value_district
#1  Baghlan City    baghlan Baghlan-e Jadid

#2   Dawlat abad     faryab Dawlat Abad 
# Dawlat gibt es zwei mal im GADM sowie im Tali Datensatz, aber beiden haben im Tali den gleichen Value, deswegen ist eine "Verwechslung" methodisch unproblematisch

#3      Kohistan     faryab Kohistan
## Die beiden Werte aus dem df_tali_cont wurden mit Kohistanat gematcht, was ein Fehler ist, dass es einen Distrikt dieses Namens bereits gibt.
## Irgendwie hat da das perf_match und das lv_2_match versagt. Das habe ich weiter oben manuell geändert.

#4         Muqur     ghazni Muqur
# Ein Distrikt-Duplikat mit gleichem Value. Unproblematisch sieh #2.
#5     Fayz abad    jawzjan
# hier ist mir wohl ein flüchtigkeitsfehler beim zuteilen der doubles unterlaufen, ich habe es oben im code korrigiert und es ollte bei erneutem durchlaufen nicht merh auftauchen

#6    Mando Zayi      khost Manduzai
# dieser Distritk IST eigentlich in df_tali_cont dem gennanten Distrikt korrekt zugeordnet (ich verstehe das Problem nicht). Im Zweifel nochmal händisch zuordnen

#7     Tere Zayi      khost Tirzayi
#Dieser Distrik wurde augenscheinlich falsch in manual_matches zugeordnet. Ich habe den Fehler dort korrigiert, sodass er bei erneutem Durchlaufen verschwinden sollte.

#8        Sarobi    paktika Surobi
# Ein Distrikt-Duplikat mit gleichem Value. Unproblematisch sieh #2.
#9     Jani Khel     paktya 
# Falsch zugeordnet bei doubles.  ich habe es oben im code korrigiert und es ollte bei erneutem durchlaufen nicht merh auftauchen
#10     Ghorband     parwan Sia Gird
# über Blick auf die Karte identifiziert

# so jetzt sollte ich das gesamte skript nochmal laufen lassen und schauen welche distrikte noch übrig sind
# diese sollte ich dann händisch per code korrigieren

#diesen code habe ich noch nicht probier unten

# Manuelles Mapping von GADM-Distrikten auf bekannte Tali-Distrikte
#  manuelle Zuordnung + Standardisierung


# 1. Manuelle Updates: dokumentiere NAME_2 & NAME_1_std, joine über GID_2
manual_updates <- tribble(
  ~GID_2,        ~NAME_2,            ~NAME_1_std, ~tali_value, ~tali_valu, ~tali_dist,
  "AFG.3.2_1",   "Baghlan City",     "baghlan",           2,           2,    "Baghlan-e Jadid",
  "AFG.8.4_1",   "Dawlat abad",      "faryab",            2,           2,    "Dawlat Abad",
  "AFG.17.5_1",  "Mando Zayi",       "khost",             4,           4,    "Manduzai",
  "AFG.9.11_1",  "Muqur",            "ghazni",            2,           2,    "Muqur",
  "AFG.2.4_1",   "Muqur",            "badghis",           2,           2,    "Muqur",
  "AFG.4.5_1",   "Dawlat abad",      "balkh",             3,           3,    "Surobi",
  "AFG.25.9_1",  "Sarobi",           "paktika",           3,           3,    "Surobi",
  "AFG.28.3_1",  "Ghorband",         "parwan",            2,           2,    "Sia Gird"
)

d_gadm_tali <- d_gadm_tali %>%
  mutate(
    tali_value = as.numeric(tali_value),
    tali_valu  = as.numeric(tali_valu)
  )

d_gadm_tali <- d_gadm_tali %>%
  left_join(manual_updates, by = "GID_2", suffix = c("", ".manual")) %>%
  mutate(
    tali_value = coalesce(tali_value.manual, tali_value),
    tali_valu  = coalesce(tali_valu.manual, tali_valu),
    tali_dist  = coalesce(tali_dist.manual, tali_dist)
  ) %>%
  select(-tali_value.manual, -tali_valu.manual, -tali_dist.manual)

d_gadm_tali %>%
  filter(is.na(tali_dist)) %>%
  nrow()

# 0 --> allen GADM Distrikten wurde ein Tali Distrikt zugeordnet

d_gadm_tali %>%
  filter(is.na(tali_value)) %>%
  print()

# Alle haben einen Tali-Value (Kontrollstatus) außer Nawa-i-Barak Zayi, der im original auch Null ist.
# Daran kann ich nichts ändern

####

# Jetzt muss ich noch die NTL Wert darein joinen

sf_ntl_annu_final <- readRDS(here("output", "cache", "sf_ntl_annu_final.rds"))

# nur die relevanten Spalten aus d_gadm_tali
# Geometrie entfernen, damit es kein sf-Objekt mehr ist

tali_info <- d_gadm_tali %>%
  st_drop_geometry() %>%
  select(NAME_1, NAME_2, tali_value, tali_dist, tali_valu)

# Führe den Left Join durch anhand von NAME_1 und NAME_2
ntl_tali <- sf_ntl_annu_final %>%
  left_join(tali_info, by = c("NAME_1", "NAME_2"))

saveRDS(ntl_tali, here("output", "cache", "ntl_tali.rds"))


# TODO : Es scheint so, als hätten alle Distrikte wo mehrere Distrikte gemergt wurden, ein Problem damit tali_valu anzuzugen.
# Also was die Zusammensetzung des tali_value Werts ist. Das wäre für die Dokumentation wichtig.

# 2. TODO : matching_doc_tali aufsetzen. Mit allen Zuordnungen und der Methode und den späteren Werten

# nächstes Skript zur Analyse ist tali_con
