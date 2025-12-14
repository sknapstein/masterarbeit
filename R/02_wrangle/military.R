library(here)
library(dplyr)
library(stringr)
library(readr)
library(sf)
library(purrr)
library(writexl)
library(readxl)
library(tidyr)




military_table <- readRDS(here("output", "military.rds"))

# okay, ich muss hier einige dinge aussortieren

# Spalte Origin führt die Provinz
# man könnte daraus eine neue Spalte machen, indem man immer "Province Installtions" entfernt

military_table <- military_table %>%
  mutate(
    province = str_remove(origin, " Province Installations"),
    district = str_remove(District, " District")
  )

nrow(military_table)
#404 installations

#1 alle outpost die keinen distrikt angegeben haben sind für mich unbrauchbar

military_table <- military_table %>%
  filter(!is.na(District) & District != "")

nrow(military_table)
#214 installations

#2 alle, die bis zu einem gewissen jahr wieder geschlossen wurden
# vielleicht würde sich das jahr 2018 anbieten weil ich mir auch keine Nachtlichtdaten vorhehr angucke

military_table <- military_table %>%
  filter(!str_detect(Closed, regex("Closed", ignore_case = TRUE))) %>%
  mutate(
    closed_year = str_extract(Closed, "20\\d{2}"),
    closed_year = as.numeric(closed_year)
  )

#military_table %>%
 # select(Closed, closed_year) %>%
  # View()
## Nur zum testen aber das hat bestens funktioniert

military_table <- military_table %>%
  filter(is.na(closed_year) | closed_year >= 2018)


nrow(military_table)
# 111 installations

# AN DEM PUNKT MUSS ICH LEIDER DIE QUELLEN FILTERN

military_table <- military_table %>%
  filter(
    !is.na(Notes),
    Notes != "",
    !str_detect(Notes, regex("\\[citation needed\\]", ignore_case = TRUE)),
    str_detect(Notes, fixed("["))
  )

nrow(military_table)
#62

# jetzt check ich die zitationen händisch
# dafür erstelle ich eine neue spalte

military_table <- military_table %>%
  mutate(
    cite_numb = str_extract_all(Notes, "\\[(\\d+)\\]"),
    cite_numb = map_chr(cite_numb, ~ {
      nums <- as.integer(str_extract_all(.x, "\\d+")[[1]])
      if (length(nums) == 0) return(NA_character_)
      paste(sort(nums), collapse = ",")
    })
  )

# als excel speichern um es zu überprüfen

write_xlsx(military_table, path = here::here("output", "military_table.xlsx"))

# Jetzt das ganze wieder lesen

military_table_v <- read_xlsx(here("input", "military_table_edit.xlsx"))

military_table_v <- military_table_v %>%
  filter(verified == "yes")

nrow(military_table_v)
# 57 einträge

# jetzt will ich in umwandeln sodass mir nur die districts angezeigt werden
# mehr brauch ich ja im endeffekt nicht

military_districts <- military_table_v %>%
  filter(!is.na(province), !is.na(district),
  !str_detect(province, regex("Unknown"))
  ) %>%
  
  group_by(province, district) %>%
  summarise(
    # 1. Anzahl Installationen zählen
    n_installations = n(),
    
    # 2. Einmalige Types sammeln
    types = paste(unique(na.omit(Type)), collapse = ", "),
    
    # 3. Alle Forces-Texte als Ganzes sammeln (nicht zerlegen)
    forces = paste(unique(na.omit(Forces)), collapse = ", "),
    
    .groups = "drop"
  ) %>%
  
  # 4. Binärmerkmal ergänzen
  mutate(military_present = 1) 

nrow(military_districts)
# 63 distrikte 
## SHIT, NUR NOCH 37
## AUFGRUND DER SCHLECHTEN QUELLENLAGE MUSSTE HABE ICH INSTALLATION EINTRÄGE GELÖSCHT
## DESWEGEN SIND ES JETZT NUR NOCH 37 DISTRIKTE, DENEN GESICHERT EINE NATO INSTALLATION ZUGEORDNET WERDEN KANN


# Die muss ich jetzt wieder mit GADM mergen

gadm_2 <- st_read(here("input", "Geo", "gadm41_AFG_2.shp"))

military_std <- military_districts %>%
  mutate(
    province_std = str_to_lower(str_squish(province)),
    district_std = str_to_lower(str_squish(district))
  )

gadm_std <- gadm_2 %>%
  st_drop_geometry() %>%
  distinct(NAME_1, NAME_2) %>%
  mutate(
    province_std = str_to_lower(str_squish(NAME_1)),
    district_std = str_to_lower(str_squish(NAME_2))
  )
perfect_matches <- military_std %>%
  inner_join(
    gadm_std,
    by = c("province_std", "district_std")
  ) %>%
  mutate(perf_match = 1)


unmatched_military <- military_std %>%
  anti_join(
    gadm_std,
    by = c("province_std", "district_std")
  )


library(fuzzyjoin)

lv1_matches <- military_std %>%
  anti_join(perfect_matches, by = c("province_std", "district_std")) %>%
  stringdist_inner_join(
    gadm_std,
    by = c("province_std", "district_std"),
    method = "lv",
    max_dist = 1,
    distance_col = "dist"
  ) %>%
  # 1. umbenennen der military-Spalten zurück auf Originalnamen
  rename(
    province_std = province_std.x,
    district_std = district_std.x,
  ) %>%
  # 2. Entferne alle .y-Spalten aus gadm_std
  select(
    -ends_with(".y")
  ) %>%
  mutate(lv_1_match = 1)


# levenstein 2 matching

lv2_matches <- military_std %>%
  anti_join(perfect_matches, by = c("province_std", "district_std")) %>%
  anti_join(lv1_matches, by = c("province_std", "district_std")) %>%
  stringdist_inner_join(
    gadm_std,
    by = c("province_std", "district_std"),
    method = "lv",
    max_dist = 2,
    distance_col = "dist"
  ) %>%
  # Spalten aus military_std zurückbenennen
  rename(
    province_std = province_std.x,
    district_std = district_std.x,
  ) %>%
  # GADM-.y-Spalten entfernen (außer falls du z. B. NAME_1 behalten willst)
  select(
    -ends_with(".y")
  ) %>%
  mutate(lv_2_match = 1)

all_matches <- bind_rows(perfect_matches, lv1_matches, lv2_matches)

# die letzen 13 distrikte finden die ich händisch matchen muss

to_match_manually <- military_districts %>%
  anti_join(all_matches, by = c("province", "district")) %>%
  mutate(
    NAME_1 = NA_character_,
    NAME_2 = NA_character_
  )


write_xlsx(to_match_manually, here::here("output", "military_matches_manu.xlsx"))

## HIER zwischendrin händisch zuordnen
# (die zuordnun war noch dieselbe wie davor)

military_matches_manu <- readxl::read_xlsx(here("input", "military_matches_manu_edit.xlsx"))

military_matches_manu <- military_matches_manu %>%
  mutate(inve_match = 1L)


all_matches <- bind_rows(all_matches, military_matches_manu)

# jetzt all matches wichtige info mit gadm matchen

# 1. Spalten aus all_matches vorbereiten
military_info <- all_matches %>%
  filter(!is.na(NAME_2)) %>%
  select(NAME_1, NAME_2, n_installations, types, forces, military_present)

# ich hatte hier vorhin ein duplikat, deswegen entferne ich vorsichtshalber alle

military_info <- military_info %>%
  group_by(NAME_1, NAME_2) %>%
  summarise(
    n_installations = sum(n_installations, na.rm = TRUE),
    types = paste(unique(types), collapse = ", "),
    forces = paste(unique(forces), collapse = ", "),
    military_present = max(military_present, na.rm = TRUE),  # oder: 1, falls du nur Präsenz markieren willst
    .groups = "drop"
  )


# 2. Join mit gadm_2
gadm_with_military <- gadm_2 %>%
  left_join(military_info, by = c("NAME_1", "NAME_2"))


gadm_with_military <- gadm_with_military %>%
  mutate(military_present = replace_na(military_present, 0))

saveRDS(gadm_with_military, here::here("output", "gadm_with_military.rds"))


# Military Distrikte VIIRS daten joinen

# NTL DATA
sf_ntl_annu_final <- readRDS(here("output", "cache", "sf_ntl_annu_final.rds"))

gadm_with_military <- gadm_with_military %>%
  mutate(join_key = paste(NAME_1, NAME_2, sep = "_"))


# Mergen (geometry erstmal weglassen, um Konflikte zu vermeiden)
ntl_military <- left_join(
  gadm_with_military %>% select(-geometry),
  sf_ntl_annu_final %>% 
    st_drop_geometry() %>% 
    select(join_key, starts_with("NTL_")),
  by = "join_key"
)


##

gadm_with_military <- readRDS(here("output", "cache", "gadm_with_military.rds"))

# ein paar deskriptive statistiken

unique(gadm_with_military$types)

unique(gadm_with_military$forces)

unique(gadm_with_military$n_installations)

table(gadm_with_military$n_installations)




## TODO ein matching_doc zur matching nachvollziehung erstellen

# MATCHING DOC

all_matches <- all_matches %>%
  mutate(
    # 1. Neue Spalte no_match: 1 wenn NAME_2 fehlt, sonst 0
    no_match = if_else(is.na(NAME_2), 1, 0),
    
    # 2. Alle NA in den genannten Spalten zu 0
    perf_match   = replace_na(perf_match, 0),
    no_match     = replace_na(no_match, 0),
    lv_1_match   = replace_na(lv_1_match, 0),
    lv_2_match   = replace_na(lv_2_match, 0),
    inve_match   = replace_na(inve_match, 0),
    
    # 3. Wenn kein Match, dann inve_match = 0 setzen (zwingend)
    inve_match = if_else(no_match == 1, 0, inve_match)
  )

military_matching_doc <- all_matches %>%
  select(
    province,
    district,
    n_installations,
    types,
    forces,
    NAME_1,
    NAME_2,
    perf_match,
    lv_1_match,
    lv_2_match,
    inve_match,
    no_match
  ) %>%
  rename(
    GADM_province = NAME_1,
    GADM_district = NAME_2
  )

## SPEICHERN

write.csv(military_matching_doc, here::here("output", "military_matching_doc.csv"), row.names = FALSE)

