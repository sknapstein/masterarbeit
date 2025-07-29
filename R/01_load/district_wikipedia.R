library(httr)
library(jsonlite)
library(dplyr)
library(readr)
library(here)

district_mapping_2 <- read_csv2(here("output", "district_mapping_2.csv"))

get_wiki_url <- function(district) {
  query <- URLencode(district)
  url <- paste0("https://en.wikipedia.org/w/api.php?action=opensearch&search=", query, "&limit=1&namespace=0&format=json")
  
  response <- GET(url)
  if (status_code(response) == 200) {
    content_list <- fromJSON(content(response, as = "text"))
    links <- content_list[[4]]
    if (length(links) > 0) {
      return(links[1])
    } else {
      return(NA)
    }
  } else {
    return(NA)
  }
}

district_mapping_2 <- district_mapping_2 %>%
  rowwise() %>%
  mutate(Link = ifelse(is.na(Link), get_wiki_url(District), Link)) %>%
  ungroup()

write_csv2(district_mapping_2, here("output", "district_mapping_2_with_wiki.csv"))


