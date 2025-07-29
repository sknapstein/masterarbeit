#die idee ist, die koordinaten von den wikipedia-seiten zu scrapen



#so, wenn alle links daliegen folgende reihenfolge
#nur link benutzen, wenn noch kein wert (außer NA) in mapped_district spalte ist und wenn keine koordniaten in spalte coordinates sind
#falls doch erstmal die koordinaten in spalte coordinates nutzen
#falls nicht, dann folgt der code, der die koordinaten von der website scrapt und daraus einen punkt macht usw


#mit den koordianten dann punkte zu erstellen sf()
#und diese punkte dann mit den GADM vektoren der Distrikte zu vergleichen
#und zu fragen mit welchem vektor /distrik der punkt übereinstimmt
#das am besten zwischenzeitlich mal auf der karte angucken um zu überprüfen, dass man keinen mist macht


library(dplyr)
library(readr)
library(rvest)
#install.packages("parzer")
library(parzer)
library(here)
library(stringr)
library(tidyr)



# Daten einlesen (z. B. aus CSV)
df_district_mapping <- read_csv2(here("output", "district_mapping_2_with_wiki.csv"))

# Funktion zum Scrapen von Koordinaten
get_coordinates_from_url <- function(wikipedia_url) {
  tryCatch({
    wikipedia_url |>
      read_html() |>
      html_element(".geo-dms") |>
      html_text()
  }, error = function(e) {
    return(NA)  # Fehlerbehandlung
  })
}

# Nur bei fehlender Koordinate & leerem mapped_district.y scrapen
df_dist_mapp_coods <- df_district_mapping %>%
  rowwise() %>%
  mutate(Coordinates = if (
    (is.na(Coordinates) | Coordinates == "") &
    (is.na(`mapped_district.y`) | `mapped_district.y` == "")
  ) {
    get_coordinates_from_url(Link)
  } else {
    Coordinates
  }) %>%
  ungroup()

# 🧹 Funktion zur Bereinigung problematischer Koordinaten
clean_coordinates <- function(coord_string) {
  coord_string %>%
    str_replace_all("\\\\xa0|\\\\xb0", "°") %>%
    str_replace_all("O", "E") %>%
    str_replace_all("\\?", "") %>%
    str_replace_all(" ", " ") %>%  # non-breaking space
    str_squish()
}

# 🧼 Nur problematische Koordinaten bereinigen
df_cleaned_coords <- df_dist_mapp_coods %>%
  mutate(Coordinates_clean = ifelse(
    !is.na(Coordinates) & !str_detect(Coordinates, "°"),
    clean_coordinates(Coordinates),
    Coordinates
  ))

# 📍 Koordinaten parsen
df_with_parsed_coords <- df_cleaned_coords %>%
  rowwise() %>%
  mutate(parsed = if (
    !is.na(Coordinates_clean) && is.na(mapped_district.y)
  ) {
    list(parzer::parse_llstr(Coordinates_clean))
  } else {
    list(tibble(lat = NA_real_, lon = NA_real_))
  }) %>%
  unnest_wider(parsed) %>%
  ungroup()  # Teilt die Liste in Spalten lat / lon

df_with_parsed_coords %>%
  filter(is.na(lat) & is.na(mapped_district.y)) %>%
  View()

## test ob in jeder zeile entweder mapped_district.y oder die koordinaten ausgefüllt sind
## ergebnis: es hat geklappt! 0

#spalten sortieren

df_with_parsed_coords_orde <- df_with_parsed_coords %>%
  select(
    District,
    Province,
    mapped_district.y,
    mapped_province.y,
    Link,
    Kommentar,
    Coordinates_clean,
    lat,
    lon,
    everything()
  )


# Ergebnis speichern
write_csv2(df_with_parsed_coords_orde, here("output", "district_mapping_with_coords.csv"))
