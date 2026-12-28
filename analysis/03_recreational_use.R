# Recreational activities (Louis, RapportLouis.qmd)
# Original team analysis; selected sections only.
# Run from the repository root: Rscript analysis/<script>.R [data_directory]

library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(lsr)

args <- commandArgs(trailingOnly = TRUE)
data_dir <- if (length(args)) args[1] else "data"
dir.create("results", showWarnings = FALSE)
data_44 <- readRDS(file.path(data_dir, "BDD_44v.rds"))

# Figure 9: original stacked proportions; report labels and colours restored.
vars <- c("IC177Q01JA_2","IC177Q02JA_2","IC177Q03JA_2","IC177Q05JA_2","IC177Q06JA_2")

# ordre (du plus faible au plus élevé) — adapte si tu veux l’inverse
ordre_heures <- c(">5 h", "3-5 h","1-3 h", "<1 h")

# NOMS lisibles (à adapter à tes intitulés exacts)
labels_vars <- c(
  IC177Q01JA_2 = "Jeux vidéo",
  IC177Q02JA_2 = "Réseaux sociaux",
  IC177Q03JA_2 = "Internet hors réseaux sociaux",
  IC177Q05JA_2 = "Messagerie en ligne",
  IC177Q06JA_2 = "Tutoriels / podcasts"
)

p <- data_44 %>%
  select(all_of(vars)) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "modalite") %>%
  filter(!is.na(modalite), modalite != "Non renseigné") %>%
  mutate(
    modalite = factor(modalite, levels = ordre_heures),
    variable = factor(variable, levels = vars, labels = labels_vars[vars])
  ) %>%
  ggplot(aes(x = variable, fill = modalite)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = percent) +
  coord_flip() +
  # palette plus agréable + lisible (Okabe-Ito, daltonien-friendly)
  scale_fill_manual(
    values = c("<1 h"="#2C7BB6", "1-3 h"="#ABD9E9", "3-5 h"="#FDAE61", ">5 h"="#D7191C"),
    breaks = ordre_heures
  ) +
  labs(x = NULL, y = "%", fill = "Temps/jour") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank())
ggsave("results/diagramme_activites_numeriques.png", p, width = 8, height = 2, dpi = 300)

# Original ANOVA and eta-squared, including the non-response category.
modele1 <- aov( moy_3_notes ~ IC177Q01JA_2, data = data_44)
print(etaSquared(modele1))

modele2 <- aov( moy_3_notes ~ IC177Q02JA_2, data = data_44)
print(etaSquared(modele2))

modele3 <- aov( moy_3_notes ~ IC177Q03JA_2, data = data_44)
print(etaSquared(modele3))

modele5 <- aov( moy_3_notes ~ IC177Q05JA_2, data = data_44)
print(etaSquared(modele5))

modele6 <- aov( moy_3_notes ~ IC177Q06JA_2, data = data_44)
print(etaSquared(modele6))

# Appendix: original five-panel density plot.
vars <- c(
  "IC177Q01JA_2",
  "IC177Q02JA_2",
  "IC177Q03JA_2",
  "IC177Q05JA_2",
  "IC177Q06JA_2"
)

ordre_heures <- c("<1 h", "1-3 h", "3-5 h", ">5 h", "Non renseigné")

labels_types <- c(
  "IC177Q01JA_2" = "Jeux vidéo",
  "IC177Q02JA_2" = "Réseaux sociaux",
  "IC177Q03JA_2" = "Internet hors réseaux sociaux",
  "IC177Q05JA_2" = "Messagerie en ligne",
  "IC177Q06JA_2" = "Tutoriels / podcasts"
)

long <- data_44 %>%
  select(moy_3_notes, all_of(vars)) %>%
  pivot_longer(
    cols = all_of(vars),
    names_to = "type",
    values_to = "heures"
  ) %>%
  mutate(
    type = factor(type, levels = vars, labels = labels_types[vars]),
    heures = factor(heures, levels = ordre_heures)
  ) %>%
  filter(!is.na(moy_3_notes), !is.na(heures))

pal_heures <- c(
  "<1 h" = "#2C7BB6",
  "1-3 h" = "#ABD9E9",
  "3-5 h" = "#FDAE61",
  ">5 h" = "#D7191C",
  "Non renseigné" = "grey75"
)

p_densites_activites <- ggplot(
  long,
  aes(x = moy_3_notes, colour = heures, fill = heures)
) +
  geom_density(alpha = 0.18, linewidth = 0.8, adjust = 1.1) +
  facet_wrap(~type, ncol = 2, scales = "fixed") +
  scale_colour_manual(values = pal_heures, drop = FALSE) +
  scale_fill_manual(values = pal_heures, drop = FALSE) +
  labs(
    x = "Note moyenne [0:1000]",
    y = "Densité",
    colour = "Temps/jour",
    fill = "Temps/jour"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "bottom",
    strip.text = element_text(size = 10, face = "bold"),
    panel.spacing = unit(0.8, "lines")
  )

p_densites_activites

ggsave(
  filename = "results/densites_activites_numeriques_notes.png",
  plot = p_densites_activites,
  width = 9,
  height = 6,
  dpi = 300
)

# Figure 10: selected panel from the same original density analysis.
# The exact historical single-panel plotting block was not recovered.
p_tutorials <- p_densites_activites %+% filter(long, type == "Tutoriels / podcasts") +
  facet_null()
ggsave("results/densites_tutoriels_podcasts_notes.png", p_tutorials, width = 7, height = 5, dpi = 300)
