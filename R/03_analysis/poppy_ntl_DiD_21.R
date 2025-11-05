# hier etwas mit dem neuen datensatz spielen

# ntl_poppy vereint beide datensätze

ntl_poppy <- readRDS(here("output", "cache", "ntl_poppy.rds"))

# eine coding spalte für 2021 poppy anbau
# dann diff-in-diff analyse machen


library(dplyr)
library(tidyr)
library(fixest)


quantile(ntl_poppy$"2020", probs = seq(0, 1, 0.1), na.rm = TRUE)
#80% quantil beginnt ab 170 --> substanzieller anbau beginnt
#top 20% anbauflächen
#90% 1395 hochanbaugebiete


ntl_poppy <- ntl_poppy %>%
  mutate(dummy_poppy_20 = ifelse(`2020` > 170, 1, 0))

table(ntl_poppy$dummy_poppy_20, useNA = "ifany")
#  bei 170 ha cutoff
# 0   1 
#261  67 

#bei 0 Grenzwert (wie bei anderem Paper)
#0   1 
#190 138 



did_data_poppy <- ntl_poppy %>%
  select(GID_2, GID_1, dummy_poppy_20,
         NTL_2020_avg_masked_mean, 
         NTL_2022_avg_masked_mean) %>%
  pivot_longer(
    cols = starts_with("NTL_"),
    names_to = "year",
    names_pattern = "NTL_(\\d{4})_avg_masked_mean",
    values_to = "ntl"
  ) %>%
  mutate(
    year = as.integer(year),
    post = ifelse(year > 2021, 1, 0),
    ln_ntl = log(ntl + 1)  # log(0) vermeiden
  )


did_poppy_21 <- feols(
  ln_ntl ~ i(post, dummy_poppy_20, ref = 0) | GID_2 + year,
  data = did_data_poppy,
  cluster = ~GID_1
)


summary(did_poppy_21)


#html
etable(
  did_poppy_21,
  tex = FALSE,               # → HTML statt LaTeX
  digits = 3,
  file = here::here("output", "poppy", "poppy_ntl_year_2021_DiD.html")
)

#html
etable(
  did_poppy_21,
  tex = TRUE,             
  digits = 3,
  file = here::here("output", "poppy", "poppy_ntl_year_2021_DiD.tex")
)


# Ergebnisse aufbereiten
did_tidy <- tidy(did_poppy_21) %>%
  filter(grepl("post::", term)) %>%
  mutate(
    signif = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01 ~ "**",
      p.value < 0.05 ~ "*",
      p.value < 0.1 ~ ".",
      TRUE ~ ""
    )
  )

# Plot erstellen
plot_did <- ggplot(did_tidy, aes(x = term, y = estimate)) +
  geom_col(fill = "steelblue") +
  geom_errorbar(aes(ymin = estimate - 1.96 * std.error, ymax = estimate + 1.96 * std.error), width = 0.2) +
  geom_text(aes(label = signif), vjust = -0.5, size = 6) +
  labs(
    title = "Difference-in-Differences: High vs. Low Poppy Cultivation (2020)",
    x = "Interaction Term",
    y = "Effect on log(NTL + 1)"
  ) +
  theme_minimal(base_family = "sans") +
  theme(
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    legend.background = element_rect(fill = "white", color = NA)
  )

# Plot speichern
ggsave(
  filename = "did_poppy_21_plot.png",
  plot = plot_did,
  path = here("output", "poppy"),
  width = 8,
  height = 5,
  dpi = 300
)



#### überpfüfung

did_data_poppy %>%
  select(-geometry) %>%
  group_by(year) %>%
  summarise(Anzahl = n())
