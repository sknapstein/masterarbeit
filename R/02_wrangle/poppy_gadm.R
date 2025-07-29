#code um die poppy daten mit den geodaten afghanische provinzen zu kombinieren

library(sf)
library(here)
library(ggplot2)
##install.packages("readxl")
library(readxl)
##install.packages("dplyr") # Nur nötig, wenn noch nicht installiert
library(dplyr)
library(readr) #to read excel
##install.packages("stringr")
library(stringr)
#für fuzzy join 
library(fuzzyjoin)

# Pfad zu deinem Shapefile-Ordner
data_afg_districts <- here("input", "Geo", "gadm41_AFG_2.shp")
# Lade die Provinzdaten
gadm_2 <- st_read(data_afg_districts)
nrow(gadm_2) #wie viele distrikte werden hier aufgeführt
gadm_2_names <- unique(gadm_2$NAME_2)

#View(gadm_2) #falls ich mir tabelle in r ansehen will

# Überblickskarte
#ggplot(data = gadm_2) +
  #geom_sf(fill = "lightblue", color = "black") +
  #ggtitle("Provinces of Afghanistan") +
  #theme_minimal()


#Den Poppy Datensatz laden
poppy <- read_excel(here("input" ,"district_estimates_w_2014-2022.xls")) 
#unique(poppy$District) #überprüfen der district spalte
#poppy datensatz noch unbrauchbar weil er auch totals in spalten entählt

d_poppy <- poppy %>%
  filter(!is.na(District), District != "Districts") %>%    #Bereinigen: Zeilen mit NA oder "Districts" selbst entfernen
  filter(!str_detect(tolower(Province), "total|province")) %>%
  mutate(
    District_std = District %>%
      tolower() %>%  # kleinbuchstaben
      str_trim() %>%  # Leerzeichen entfernen
      str_replace_all("[^a-z0-9 ]", ""), # Sonderzeichen raus (optional)
    Province_std = Province %>%
      tolower() %>%      
      trimws() %>%
      str_replace_all("[^a-z0-9 ]", "")
  )

#bereinigter datensatz enthält 414 observations (distrikte)

d_gadm <- gadm_2 %>%
  mutate(
    NAME_2_std = NAME_2 %>%
      tolower() %>%
      str_trim() %>%
      str_replace_all("[^a-z0-9 ]", ""),
    NAME_1_std = NAME_1 %>%
      tolower() %>%
      str_trim() %>%
      str_replace_all("[^a-z0-9 ]", "")
  )

saveRDS(d_gadm, here("output", "cache", "d_gadm.rds"))


#Suche nach exakten Matches

poppy_keys <- paste(d_poppy$District_std, d_poppy$Province_std)
gadm_keys <- paste(d_gadm$NAME_2_std, d_gadm$NAME_1_std)

common_keys <- intersect(poppy_keys, gadm_keys)

print(common_keys) #um alle zu sehen
length(common_keys) #zählen, es sind nur 152/413 districts 
#length(poppy_keys) --> 413


# Alle korrekt zuordenbaren Zeilen:
d_poppy_exact_matched <- d_poppy %>%
  inner_join(d_gadm, by = c("District_std" = "NAME_2_std", "Province_std" = "NAME_1_std")) %>%
  mutate(perf_match = 1, lv_2_matched = 0)
  #erstellt zwei spalten um später zusammenzuordnen wie die distrikte gematched wurden

# Nicht exakt gematchte
d_poppy_unmatched <- d_poppy %>%
  filter(!paste(District_std, Province_std) %in% common_keys)

#fuzzy matching aber provinz ist exakt
d_fuzzy_matched <- stringdist_inner_join(
  d_poppy_unmatched, d_gadm,
  by = c("Province_std" = "NAME_1_std", "District_std" = "NAME_2_std"),
  method = "lv",
  max_dist = c(0, 2)  # 0 = exakt für Provinz, 2 = fuzzy für Distrikt
)%>% 
  mutate(perf_match = 0, lv_2_matched = 1)   %>%
  #s.o.
  select(District_std, NAME_2_std, Province_std, NAME_1_std, everything())
  #zur kontrolle die wichtigen spalten an den anfang

d_poppy_matches_2 <- bind_rows(d_poppy_exact_matched, d_fuzzy_matched)

# ich habe gemerkt dass da ein textbaustein drin ist, den ich in poppy_gadm_join schon gesäubert habe
# deswegen mache ich das hier auch noch kurz

d_poppy_matches_2_c <- d_poppy_matches_2 %>%
  mutate(across(all_of(jahr_cols), ~ {
    case_when(
      . == "-" ~ 0,                                   # explizit als Null werten
      str_detect(., "^[0-9,.]+$") ~ as.numeric(str_replace_all(., ",", ".")),  # gültige Zahlen
      TRUE ~ NA_real_                                 # alles andere zu NA
    )
  }))

#SPEICHERN, DAMIT ES DANACH WIEDER BENUTZT UND GEMERGED WERDEN KANN
saveRDS(d_poppy_matches_2_c, here("output", "cache", "d_poppy_matches_2_c.rds"))


# Long-Format, um einzelne Zellen zu prüfen, welche Zellen zu NAs werden
problematic_values_2 <- d_poppy_matches_2 %>%
  select(District, Province, all_of(jahr_cols)) %>%
  pivot_longer(cols = all_of(jahr_cols), names_to = "year", values_to = "value") %>%
  filter(
    !is.na(value),  # leere Zellen ignorieren
    !value %in% c("-"),  # gültige Nullwerte separat behandelt
    !str_detect(value, "^[0-9]+([.,][0-9]+)?$")  # kein gültiger Zahlenwert
  )

# Zeige Ergebnis
print(problematic_values_2)


##Nur NAME_2_std und NAME_1_std fehlen in der finalen Tabelle für den Teil der d_poppy_exact_matched
## aber ich glaube das ist okay, weil ich die nicht wieder benötige danach

#nrow(d_poppy_matches_2) 
# es sind nun 212 matched districts

#unmachted distrikte

#das sind alle gematcheten distrikte und provinzen in einem key
matched_keys_2 <- paste(d_poppy_matches_2$District_std, d_poppy_matches_2$Province_std)

#die werden aus den normale poppy rausgefiltert

d_poppy_unmatched_2 <- d_poppy %>%
  filter(!paste(District_std, Province_std) %in% matched_keys_2)

nrow(d_poppy_unmatched_2) #noch 201 to go


#extrahieren für händisches matching

# Optional: Leere Spalten für Mapping vorbereiten
d_poppy_unmatched_2 <- d_poppy_unmatched_2 %>%
  mutate(
    mapped_district = "",
    mapped_province = ""
  )

#mit der bisherigen arbeit verbinden, um die nicht doppelt zu machen

district_mapping <- read_csv2(here("input", "district_mapping.csv"))  # oder read_excel()

# Du möchtest d_poppy_unmatched_2 und district_mapping so joinen, dass die Spalten mapped_district aus district_mapping und District aus d_poppy_unmatched_2 aufeinanderpassen

d_poppy_unmatched_21 <- d_poppy_unmatched_2 %>%
  left_join(district_mapping %>% select(District, Province, mapped_district, mapped_province, Kommentar, Link),
            by = c("District", "Province"))

colnames(d_poppy_unmatched_21)

#unnötige spalten löschen, die sich irgendwie angesammelt haben
d_poppy_unmatched_21 <- d_poppy_unmatched_21 %>%
  select(District, Province, mapped_district.y, mapped_province.y, Link, Kommentar, everything())

        
# Exportieren als CSV
write.csv2(d_poppy_unmatched_21, here("output", "district_mapping_2.csv"), row.names = FALSE)


