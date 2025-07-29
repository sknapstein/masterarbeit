#hier sollte ich ein dokumentationsfile erstellen

#Erstelle einen separaten "Matching-Dokumentationsdatensatz" auf Ursprungs-District-Ebene:

matching_1 <- df_coords_w_province_cleaned %>%
  select(District, Province, mapped_district.y, mapped_province.y,
         coor_match, manu_name_match, no_match, inve_match) %>%
  rename(
    mapped_NAME_2 = mapped_district.y,
    mapped_NAME_1 = mapped_province.y
  )

# Namen vereinheitlichen
matching_2 <- d_poppy_matches_2_c %>%
  rename(
    mapped_NAME_2 = NAME_2,
    mapped_NAME_1 = NAME_1
  ) %>%
  select(District, Province, mapped_NAME_2, mapped_NAME_1,
         perf_match, lv_2_matched)  
# andere Matching-Infos aus dieser Quelle

matching_doc <- bind_rows(matching_1, matching_2)
matching_doc <- matching_doc  %>% rename(
  lv_2_match = lv_2_matched) #umbenennen zur einheitlichkeit


# Relevante Spalten identifizieren
matching_cols <- c("coor_match", "manu_name_match", "no_match", "inve_match", "perf_match", "lv_2_match")
matching_cols <- intersect(matching_cols, colnames(matching_doc))  # nur die, die es wirklich gibt

# NA durch 0 ersetzen
matching_doc[matching_cols] <- lapply(
  matching_doc[matching_cols],
  function(x) ifelse(is.na(x), 0, x)
)

#Das ist deine detaillierte Matching-Dokumentation, aus der man für jeden District sehen kann, wie die Zuordnung entstanden ist.

# Zeilenweise prüfen
row_sums <- rowSums(matching_doc[matching_cols])

# Übersicht anzeigen
table(row_sums == 0)  # sollte idealerweise nur FALSE enthalten #-> enthält 413 FALSE :)

# Falls TRUE vorkommt: diese Zeilen anzeigen # gibts aber nicht
matching_doc[row_sums == 0, ]

library(here)
write.csv(matching_doc, here("output", "poppy_matching_doc"))

#"Für jede Zuordnung zu einem GADM-Distrikt wurde dokumentiert, ob die Verknüpfung über Koordinaten, manuelle Namenszuweisung oder andere Merkmale erfolgte. Eine vollständige Dokumentation der Matchingmethoden auf Ursprungs-Distrikt-Ebene findet sich in Tabelle X / Anhang Y."