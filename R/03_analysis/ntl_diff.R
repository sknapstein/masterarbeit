


df_diff_2020_2022 <- df_ntl_annu_final %>%
  select(NAME_1, NAME_2, NTL_2020_avg_masked_mean, NTL_2022_avg_masked_mean) %>%
  mutate(diff_2020_2022 = NTL_2020_avg_masked_mean - NTL_2022_avg_masked_mean) %>%
  arrange(desc(diff_2020_2022))  # sortiert: wer hat am meisten verloren?

head(df_diff_2020_2022, 10)  # stärkster Rückgang
tail(df_diff_2020_2022, 10)  # evtl. Zuwachs
