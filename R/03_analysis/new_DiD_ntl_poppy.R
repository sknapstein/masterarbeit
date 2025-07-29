# hier die finale version

# ein hinweis schon mal vorab: ich sollte später clustered SE auf Provinzebene benutzen

library(dplyr)
library(tidyr)
library(here)
library(fixest)


# hier erstelle ich die treatment dummy variable
# an der sollte ich später nochmal heruamschrauben
# denkbar wäre auch eine 

ntl_poppy <- readRDS(here("output", "cache", "ntl_poppy.rds"))


ntl_poppy <- ntl_poppy %>%
  mutate(dummy_poppy_20 = ifelse(`2020` > 1000, 1, 0))

table(ntl_poppy$dummy_poppy_20, useNA = "ifany")
# 0   1 
#277  51 


# ich muss meine tabelle erstmal in das long format bringen

ntl_long <- ntl_poppy %>%
  select(join_key, dummy_poppy_20, NAME_1, starts_with("NTL_")) %>%
  pivot_longer(cols = starts_with("NTL_"),
               names_to = "year",
               names_pattern = "NTL_(\\d+)_avg_masked_mean",
               values_to = "ntl") %>%
  mutate(year = as.integer(year),
         ln_ntl = log(ntl + 1),  # +1 falls ntl=0 irgendwo vorkommt
         post = ifelse(year > 2021, 1, 0),
         treated = dummy_poppy_20,
         time_fe = factor(year),
         district_fe = factor(join_key)) %>%
  filter(year != 2020)

## DAS SCHÄTZUNGSMODELL ##

did_model <- feols(
  ln_ntl ~ treated * post | district_fe + time_fe,
  data = ntl_long
)

summary(did_model, cluster = ~NAME_1)



