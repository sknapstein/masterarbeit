library(gitignore)
library(httr)

#code für speichern von annual average data 
#TODO das gleiche auch für monthly data schreiben
  
#login daten noch einsetzen

username <- "simon.knapstein@gmail.com"
##ACHTUNG NICHT RAUSGEBEN
password <- #gitignore benutzen


years_v21 <- 2018:2021
#years_v22 <- 2022:2024

#für über 2021 müsste ich die schleife nochmal mit dem anderen datensatz v22 machen
     
VIIRS_data_annual <- "input/VNL annual"
dir.create(VIIRS_data_annual, showWarnings = FALSE)
     
# Download-Schleife für v21 (2018–2021)
for (year in years_v21) {
  file_name <- paste0("VNL_v2_npp_", year, "_global_vcmslcfg_c202109061500.avg_rad.tif")
  full_url  <- paste0("https://eogdata.mines.edu/nighttime_light/annual/v21/", year, "/", file_name)
  dest_path <- file.path(VIIRS_data, file_name)
  
  message("Lade: ", file_name)
  GET(full_url, write_disk(dest_path, overwrite = TRUE))
}

# Download-Schleife für v22 (2022–2024)
#for (year in years_v22) {
 # file_name <- paste0("VNL_v2_npp_", year, "_global_vcmslcfg_c202301191700.avg_rad.tif")
  #full_url  <- paste0("https://eogdata.mines.edu/nighttime_light/annual/v22/", year, "/", file_name)
  #dest_path <- file.path(VIIRS_data, file_name)
  
  #message("Lade: ", file_name)
  #GET(full_url, write_disk(dest_path, overwrite = TRUE))
#}
    


    
     