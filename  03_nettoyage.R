
loto <- loto_raw |>
  mutate(
    date_de_tirage = lubridate::dmy(date_de_tirage), # conversion en format date
    annee_numero_de_tirage = paste0(
      year(date_de_tirage),
      stringr::str_sub(as.character(annee_numero_de_tirage), -3)
    )
  ) |>
  rename(id = annee_numero_de_tirage)
loto[seq(0,100),'jour_de_tirage']
loto
loto |>
  select(
    -contains("second_tirage"),
    -contains("codes_gagnants"),
    -contains("date_de_forclusion"),
    -contains("numero_7"),
    -devise
  )

numeros <- loto |>
  tidyr::pivot_longer(
    cols = starts_with("boule_"),
    values_to = "numero"
  ) |>
  group_by(numero) |>
  summarise(
    nombre_sorties = n(),
    derniere_sortie = max(date_de_tirage)
  )

numeros |>
  arrange(derniere_sortie) #le numéro 36
loto |>
  ggplot(aes(x = rapport_du_rang1)) +
  geom_histogram(
    bins = 20,
    fill = "steelblue",
    color = "white"
  ) +
  scale_x_continuous(
    labels = scales::label_number(big.mark = " ", decimal.mark = ",")
  ) +
  labs(
    title = "Distribution des gains au rang 1",
    x = "Gain au rang 1 (€)",
    y = "Nombre de tirages"
  ) +
  theme_minimal()
