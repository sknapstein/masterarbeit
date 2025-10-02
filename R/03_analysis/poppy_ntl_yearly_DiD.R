# hier die finale version

# ein hinweis schon mal vorab: ich sollte später clustered SE auf Provinzebene benutzen

library(dplyr)
library(tidyr)
library(here)
library(fixest)
library(broom)
library(readr)
library(ggplot2)



# hier erstelle ich die treatment dummy variable
# an der sollte ich später nochmal heruamschrauben
# denkbar wäre auch eine 

ntl_poppy <- readRDS(here("output", "cache", "ntl_poppy.rds"))


ntl_poppy <- ntl_poppy %>%
  mutate(dummy_poppy_20 = ifelse(`2020` > 170, 1, 0))

table(ntl_poppy$dummy_poppy_20, useNA = "ifany")
# 0   1 
#277  51 


# ich muss meine tabelle erstmal in das long format bringen

ntl_long <- ntl_poppy %>%
  select(join_key, dummy_poppy_20, NAME_1, starts_with("NTL_")) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = "year",
    names_pattern = "NTL_(\\d+)_avg_masked_mean",
    values_to = "ntl"
  ) %>%
  mutate(
    year = as.integer(year),
    ln_ntl = log(ntl + 1),
    treated = dummy_poppy_20,
    post = ifelse(year >= 2021, 1, 0), # Behandlungsbeginn 2021
    time_fe = factor(year),
    district_fe = factor(join_key)
  )


## DAS SCHÄTZUNGSMODELL ##

did_model <- feols(
  ln_ntl ~ treated * post | district_fe + time_fe,
  data = ntl_long,
  cluster = ~ NAME_1  # Cluster auf Provinzebene
)


summary(did_model, cluster = ~NAME_1)

# ergebnisse speichern

# Ergebnisse in Data Frame umwandeln
did_results <- tidy(did_model, cluster = "NAME_1")

# Speichern
dir.create(here("output", "poppy"), showWarnings = FALSE, recursive = TRUE)
saveRDS(did_model, here("output", "Cache", "tali_ntl_year_2021_DiD_model.rds"))

# 1) HTML table for Quarto (HTML)
etable(
  did_model,
  title   = "DiD estimation",
  notes   = "Robust SE clustered at NAME_1. FE: district_fe & time_fe.",
  fitstat = ~ r2 + n,
  se      = "cluster",
  cluster = ~ NAME_1,
  tex     = FALSE,
  file    = here("output", "tali", "tali_ntl_year_2021_DiD.html"),
  replace = TRUE
)

# 2) LaTeX table for later use in your LaTeX thesis
etable(
  did_model,
  title   = "DiD estimation",
  notes   = "Robust SE clustered at NAME_1. FE: district_fe & time_fe.",
  fitstat = ~ r2 + n,
  se      = "cluster",
  cluster = ~ NAME_1,
  tex     = TRUE,
  file    = here("output", "tali", "tali_ntl_year_2021_DiD.tex"),
  replace = TRUE
)

# Mittelwerte vor und nach dem Treatment (hier: ab 2021 = post)
plot_df <- ntl_long %>%
  mutate(period = ifelse(year < 2021, "Pre", "Post")) %>%
  group_by(period, treated) %>%
  summarize(mean_ln_ntl = mean(ln_ntl, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    group = ifelse(treated == 1, "Treatment", "Control"),
    period = factor(period, levels = c("Pre", "Post"))
  )

# Plot
p_did_simple <- ggplot(plot_df, aes(x = period, y = mean_ln_ntl, group = group, color = group)) +
  geom_point(size = 3) +
  geom_line(size = 1) +
  labs(
    title = "Difference-in-Differences Illustration",
    x = "",
    y = "Mean log(NTL + 1)",
    color = ""
  ) +
  theme_minimal(base_family = "sans")

# Speichern
dir.create(here("output", "poppy"), showWarnings = FALSE, recursive = TRUE)
ggsave(
  filename = "did_yearly_treatment_control.png",
  plot = p_did_simple,
  path = here("output", "poppy"),
  width = 6,
  height = 4,
  dpi = 300
)



