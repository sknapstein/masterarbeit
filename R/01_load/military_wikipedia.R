# for scraping
library(rvest)
library(dplyr)
library(purrr)
library(parzer)

# to parse it to spatial data
library(sf)
library(rnaturalearth)
library(ggplot2)

url <- "https://en.wikipedia.org/wiki/List_of_NATO_installations_in_Afghanistan"

tables <- url %>%   
  read_html() |>
  html_table() |> 
  keep(~ncol(.x) > 1) 

table_names <- tables |> 
  map(~names(.x) |> unique()) |> 
  unlist() |> 
  discard(~.x == "")

make_first_row_to_col_names <- function(data){
  col_names <- data[1,] |> as.character()
  data[-1, ] |> 
    setNames(col_names)
}

tables_merged <- map2(tables,
                      table_names,
                      ~ .x |> make_first_row_to_col_names() |> mutate(origin = .y)) |> 
  plyr::rbind.fill()

tables_merged |> 
  head()

saveRDS(tables_merged, here("output", "military.rds"))

 