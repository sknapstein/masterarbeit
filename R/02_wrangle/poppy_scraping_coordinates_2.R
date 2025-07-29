#das ist die zweite runde nachdem poppy_scraping_coordinates die erste runde war
#hier arbeite ich mit einmal nochmal überprüften datensatz

library(dplyr)
library(readr)
library(rvest)
#install.packages("parzer")
library(parzer)
library(here)
library(stringr)
library(tidyr)



# Daten einlesen (z. B. aus CSV)
df_district_mapping_2 <- read_csv2(here("output", "district_mapping_with_coords_2.csv"))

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
df_dist_mapp_coods <- df_district_mapping_2 %>%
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
    str_replace_all("°|º|\\xb0", "°") %>%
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
df_with_parsed_coords_2 <- df_cleaned_coords %>%
  rowwise() %>%
  mutate(
    parsed = if (!is.na(Coordinates_clean) && is.na(mapped_district.y)) {
      list(parzer::parse_llstr(Coordinates_clean))
    } else {
      list(tibble(lat = NA_real_, lon = NA_real_))
    },
    lat = ifelse(is.na(lat), parsed$lat, lat),
    lon = ifelse(is.na(lon), parsed$lon, lon)
  ) %>%
  select(-parsed) %>%
  ungroup()


df_with_parsed_coords_2%>%
  filter(is.na(lat) & is.na(mapped_district.y)) %>%
  View()

## test ob in jeder zeile entweder mapped_district.y oder die koordinaten ausgefüllt sind
## ergebnis: es hat geklappt! 0

#spalten sortieren

df_with_parsed_coords_orde <- df_with_parsed_coords_2%>%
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
write_csv2(df_with_parsed_coords_orde, here("output", "district_mapping_with_coords_3.csv"))
