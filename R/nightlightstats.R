#https://github.com/JakobMie/nightlightstats/blob/master/README.md

install.packages("devtools")
library(devtools)
devtools::install_github("JakobMie/nightlightstats")


library(nightlightstats)


nightlight_calculate(
  area_names = "Afghanistan",
  time = "2016",
  shapefile_location = "C:/Users/SimonKnapstein/OneDrive - kraftwerk TUBES GmbH/Geschaeftsfuehrung_General/97_Simon Knapstein/Privat/Masterarbeit/Data/Geo",
  light_location = "C:/Users/SimonKnapstein/OneDrive - kraftwerk TUBES GmbH/Geschaeftsfuehrung_General/97_Simon Knapstein/Privat/Masterarbeit/Data/VNL/VNL annual",
  admlevel = 2)
