library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)

# Vérifier / créer le dossier de sortie si nécessaire
dir.create("images", showWarnings = FALSE, recursive = TRUE)

# Importation : Cuadro 13, cellules A13 à I15
brut <- read_excel(
  "data/anex-FIES-2025.xlsx",
  sheet = "Cuadro 13",
  range = "A13:I15",
  col_names = FALSE
)

colnames(brut) <- c(
  "dominio", "zone", "hogares",
  "camp_pct", "camp_inf", "camp_sup",
  "non_pct",  "non_inf",  "non_sup"
)

# Nettoyage : tableau « large » -> « long », étiquettes en français
donnees <- brut |>
  select(-dominio, -hogares) |>
  mutate(across(-zone, as.numeric)) |>
  pivot_longer(
    -zone,
    names_to = c("groupe", ".value"),
    names_sep = "_"
  ) |>
  mutate(
    zone = recode(
      zone,
      "Total"                             = "Total national",
      "Cabecera"                          = "Villes (cabeceras)",
      "Centros poblados y rural disperso" = "Rural"
    ),
    zone = factor(zone, levels = c("Total national", "Villes (cabeceras)", "Rural")),
    groupe = recode(
      groupe,
      "camp" = "Chef de ménage campesino/a",
      "non"  = "Chef de ménage non campesino/a"
    )
  )

# Visualisation
graphique <- ggplot(donnees, aes(x = zone, y = pct, fill = groupe)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_errorbar(
    aes(ymin = inf, ymax = sup),
    position = position_dodge(width = 0.8),
    width = 0.2,
    colour = "#2E2A2B"
  ) +
  geom_text(
    aes(label = paste0(round(pct, 1), " %")),
    position = position_dodge(width = 0.8),
    vjust = -1.8,
    size = 3.5,
    colour = "#2E2A2B"
  ) +
  scale_fill_manual(
    values = c(
      "Chef de ménage campesino/a"     = "#C0623D",
      "Chef de ménage non campesino/a" = "#8C9C7E"
    )
  ) +
  scale_y_continuous(limits = c(0, 40), expand = c(0, 0)) +
  labs(
    title = "Insécurité alimentaire modérée ou grave, Colombie, 2025",
    subtitle = "Selon l'identification campesina du chef de ménage (intervalles de confiance à 95 %)",
    x = NULL,
    y = "Prévalence (% des ménages)",
    fill = NULL,
    caption = "Source : DANE, Encuesta Nacional de Calidad de Vida (ECV), Cuadro 13"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", colour = "#4A2545"),
    panel.grid.major.x = element_blank(),
    plot.background = element_rect(fill = "#FAF6F0", colour = NA),
    panel.background = element_rect(fill = "#FAF6F0", colour = NA)
  )

# Afficher dans le panneau Graphiques de Positron
print(graphique)

# Enregistrement du graphique (et de l'aperçu pour « Mes projets »)
ggsave("images/graphique_fies_2025.png", graphique, width = 8, height = 5, dpi = 200)
ggsave("projet.png", graphique, width = 8, height = 5, dpi = 120)