library(tidyr)
library(ggplot2)

# Beispiel: Distrikt auswählen (z. B. Kabul)
district_name <- "Bakwa"

# DataFrame in Long-Format bringen
df_long <- df_ntl_annu_final %>%
  select(NAME_1, NAME_2, starts_with("NTL_")) %>%
  pivot_longer(cols = starts_with("NTL_"),
               names_to = "year",
               names_pattern = "NTL_(\\d+)_avg_masked_mean",
               values_to = "NTL") %>%
  mutate(year = as.integer(year)) %>%
  filter(NAME_2 == district_name)

# Plotten
ggplot(df_long, aes(x = year, y = NTL)) +
  geom_line(color = "darkred", linewidth = 1.2)+
  geom_point(size = 2) +
  theme_minimal() +
  labs(title = paste("Lichtintensität in", district_name),
       x = "Jahr", y = "Durchschnittliche NTL") +
  scale_x_continuous(breaks = 2018:2024)

###LOOP für mehrere Distrikte




df_long_all <- df_ntl_annu_final %>%
  select(NAME_1, NAME_2, starts_with("NTL_")) %>%
  pivot_longer(cols = starts_with("NTL_"),
               names_to = "year",
               names_pattern = "NTL_(\\d+)_avg_masked_mean",
               values_to = "NTL") %>%
  mutate(year = as.integer(year))


# Distrikte definieren

# ⬇️ Liste mit Provinz + Distrikt
districts <- list(
  list(province = "Parwan", district = "Bagram"),
  list(province = "Wardak", district = "Maydan Shahr"),
  list(province = "Kandahar", district = "Panjwayi"),
  list(province = "Badghis", district = "Murghab"),
  list(province = "Badakhshan", district = "Fayzabad")
)

# 📁 Ordner vorbereiten
dir.create(here("output", "plots"), recursive = TRUE, showWarnings = FALSE)

# 🔁 Loop über alle Einträge
for (entry in districts) {
  province_name <- entry$province
  district_name <- entry$district
  
  df_plot <- df_long_all %>%
    filter(NAME_1 == province_name, NAME_2 == district_name)
  
  p <- ggplot(df_plot, aes(x = year, y = NTL)) +
    geom_line(color = "darkblue", linewidth = 1.2) +
    geom_point(size = 2) +
    theme_minimal() +
    labs(title = paste("Lichtintensität in", district_name, "(", province_name, ")"),
         x = "Jahr", y = "Durchschnittliche NTL") +
    scale_x_continuous(breaks = 2018:2024)
  
  filename <- paste0("ntl_",
                     gsub(" ", "_", province_name), "_",
                     gsub(" ", "_", district_name), ".png")
  
  ggsave(
    filename = here("output", "plots", filename),
    plot = p,
    width = 6,
    height = 4
  )
}

