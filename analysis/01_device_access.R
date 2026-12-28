# Device ownership and association (Malo, RapportMalo.qmd)
# Original team analysis; selected sections only.
# Run from the repository root: Rscript analysis/<script>.R [data_directory]

library(dplyr)
library(ggplot2)
library(scales)
library(reshape2)

args <- commandArgs(trailingOnly = TRUE)
data_dir <- if (length(args)) args[1] else "data"
dir.create("results", showWarnings = FALSE)
pisa <- readRDS(file.path(data_dir, "BDD_32v.rds"))

# Figure 1: original recoding and bar proportions. Explicit fill mapping avoids order dependence.
pisa2 <- pisa %>%
  mutate(ST253Q01JA = recode(ST253Q01JA, 
                             "0-2" = "0 - 2", 
                             "3-5" = "3 - 5")) %>% 
  mutate(note = (PVMATH_mean + PVREAD_mean + PVSCIE_mean)/3)

pal_heures <- c(
  "0 - 2" = "#2C7BB6",        # bleu
  "3 - 5" = "#ABD9E9",       # bleu clair
  "6 - 10" = "#FDAE61",       # orange doux
  "11 +" = "#D7191C",        # rouge
  "Non renseigné" = "grey80"
)
p <- ggplot(pisa2, aes(x = ST253Q01JA, fill = ST253Q01JA)) + 
  geom_bar(aes(y = after_stat(count) / sum(after_stat(count))), show.legend = FALSE) +
  scale_fill_manual(values = pal_heures) +
  scale_y_continuous(labels = percent) + # Transforme 0.1 en 10%
  labs(x = "Nombre d'appareils numériques à domicile",
       y = "Part des élèves (%)") +
  theme_light() +
  
  theme(plot.title = element_text(hjust = 0.5, size = 13, face = "bold"),
        axis.title.x = element_text(size = 9.5, face = "bold"), axis.title.y = element_text(size = 9.5, face = "bold"))
ggsave("results/device_ownership.jpeg", p, width = 5, height = 3, dpi = 300)

pisa <- pisa %>% mutate(note = (PVMATH_mean + PVREAD_mean + PVSCIE_mean)/3)


# Calcul des statistiques par modalité
stats_notes <- pisa %>%
  group_by(ST253Q01JA) %>%
  summarise(
    Moyenne = mean(note, na.rm = TRUE),
    Q1 = quantile(note, probs = 0.1, na.rm = TRUE),
    Q9 = quantile(note, probs = 0.9, na.rm = TRUE),
    Effectif = n() # Optionnel : pour voir le nombre d'élèves par groupe
  )

# Afficher le résultat
print(stats_notes)

# Association between qualitative variables (Cramer V).
# 1. Préparation des données*
labels_complets <- c(
  "ST254Q01JA" = "Télévision",
  "ST254Q02JA" = "Ordinateur Fixe",
  "ST254Q03JA" = "Ordinateur Portable",
  "ST254Q04JA" = "Tablette",
  "ST254Q05JA" = "Liseuse",
  "ST254Q06JA" = "Smartphone"
)
qualitative_vars <- pisa[c("ST254Q01JA","ST254Q02JA","ST254Q03JA","ST254Q04JA","ST254Q05JA","ST254Q06JA")]
var_names <- colnames(qualitative_vars)
qualitative_vars <- as.data.frame(lapply(qualitative_vars, as.factor))

# Fonctions de calcul
calculate_cramer_v <- function(x, y) {
  tab <- table(x, y); if (nrow(tab) < 2 | ncol(tab) < 2) return(NA)
  chi2 <- chisq.test(tab, correct = FALSE)$statistic
  return(as.numeric(sqrt(chi2 / (sum(tab) * (min(nrow(tab), ncol(tab)) - 1)))))
}
calculate_p_val <- function(x, y) {
  tab <- table(x, y); if (nrow(tab) < 2 | ncol(tab) < 2) return(1)
  return(chisq.test(tab, correct = FALSE)$p.value)
}

# 2. Construction de la matrice (Triangle Supérieur)
n <- ncol(qualitative_vars)
v_matrix <- matrix(NA, n, n)
p_matrix <- matrix(NA, n, n)
colnames(v_matrix) <- rownames(v_matrix) <- colnames(qualitative_vars)

for (i in 1:n) {
  for (j in 1:i) { # Changement ici : j part de i jusqu'à n
    v_matrix[i, j] <- calculate_cramer_v(qualitative_vars[[i]], qualitative_vars[[j]])
    p_matrix[i, j] <- calculate_p_val(qualitative_vars[[i]], qualitative_vars[[j]])
  }
}

# 3. Formatage pour ggplot
library(reshape2)
library(dplyr)
library(ggplot2)

melted_v <- melt(v_matrix, na.rm = TRUE)
melted_p <- melt(p_matrix, na.rm = TRUE)

melted_v <- melted_v %>%
  mutate(p.value = melted_p$value,
         signif = ifelse(p.value < 0.05, "", " (ns)"))

# 4. Visualisation
p <- ggplot(data = melted_v, aes(x = Var1, y = Var2, fill = value)) + # Inversion Var1/Var2 pour l'esthétique
  geom_tile(color = "white", linewidth = 0.5) +
  
  # Échelle de couleur
  scale_fill_gradient(low = "#f1f1f1", high = "#4D9BF7", 
                      limit = c(0, 1), name = "V de Cramér") +
  
  # Texte des coefficients
  geom_text(aes(label = paste0(round(value, 2), signif)), color = "black", size = 2.8) +
  
  scale_y_discrete(limits = rev(var_names),
                   labels = labels_complets) + # Inverse l'axe Y (met le 1er en haut)
  scale_x_discrete(labels = labels_complets,
                   position = "top") +        # Place les noms de colonnes en haut
  
  # Esthétique
  coord_fixed() +
  theme_minimal() +
  theme(
    axis.title = element_blank(),
    panel.grid = element_blank(),
    axis.text.x = element_text(angle = 45, vjust = 0, hjust = 0),
    legend.position = "right", # Légende à l'extérieur
    plot.margin = margin(10, 10, 10, 10)
  )

ggsave("results/cramer_v.png", p, width = 6, height = 5, dpi = 300)
