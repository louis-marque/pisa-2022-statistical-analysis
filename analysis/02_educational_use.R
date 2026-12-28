# Screen use for education (Mathis, rapportMathis.qmd)
# Original team analysis; selected sections only.
# Run from the repository root: Rscript analysis/<script>.R [data_directory]

library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

args <- commandArgs(trailingOnly = TRUE)
data_dir <- if (length(args)) args[1] else "data"
dir.create("results", showWarnings = FALSE)
data <- readRDS(file.path(data_dir, "BDD_32v.rds"))
data_44 <- readRDS(file.path(data_dir, "BDD_44v.rds"))

# Figure 7: educational use; original three time periods and categories.
vars <- c(
  travail_ecole = "ST326Q01JA_2",
  travail_soir = "ST326Q02JA_2",
  travail_WE = "ST326Q03JA_2"
)

ordre_heures <- c("<1 h","1-3 h","3-5 h",">5 h","Non renseigné")

long <- data_44 %>%
  select(moy_3_notes, all_of(unname(vars))) %>%
  pivot_longer(cols = all_of(unname(vars)),
               names_to = "type", values_to = "heures") %>%
  mutate(
    type = recode(type, !!!setNames(names(vars), unname(vars))),
    heures = factor(heures, levels = ordre_heures)
  )

pal_heures <- c(
  "<1 h" = "#2C7BB6",        # bleu
  "1-3 h" = "#ABD9E9",       # bleu clair
  "3-5 h" = "#FDAE61",       # orange doux
  ">5 h" = "#D7191C",        # rouge
  "Non renseigné" = "grey80" # gris
)

p <- ggplot(long, aes(x = moy_3_notes, y = heures, fill = heures)) +
  geom_boxplot(height = 0.7, outlier.size = 0.6) +
  facet_wrap(~type, nrow = 3) +
  scale_fill_manual(values = pal_heures, drop = FALSE) +
  labs(x = "Note moyenne [0:1000]", y = "Temps (en h)", fill = "Temps/jour") +
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "bottom",
    strip.text = element_text(size = 9),
    panel.spacing = unit(0.6, "lines")
  )
ggsave("results/education_time.png", p, width = 10, height = 6.2, dpi = 300)

# ANOVA by subject and frequency.
data_maths <- data %>%
  filter(!IC173Q02JA %in% c("Non renseigné", "N'a pas ce cours")) %>% droplevels()
data_maths$IC173Q02JA <- as.factor(data_maths$IC173Q02JA)

# ANOVA
modele1 <- aov(PVMATH_mean ~ IC173Q02JA, data = data_maths)
print(summary(modele1))

data_sc <- data %>%
  filter(!IC173Q03JA %in% c("Non renseigné", "N'a pas ce cours")) %>% droplevels()
data_sc$IC173Q03JA <- as.factor(data_sc$IC173Q03JA)

# ANOVA
modele2 <- aov(PVSCIE_mean ~ IC173Q03JA, data = data_sc)
print(summary(modele2))

data_lang <- data %>%
  filter(!IC173Q01JA %in% c("Non renseigné", "N'a pas ce cours")) %>% droplevels()
data_lang$IC173Q01JA <- as.factor(data_lang$IC173Q01JA)

# ANOVA
modele3 <- aov(PVREAD_mean ~ IC173Q01JA, data = data_lang)
print(summary(modele3))

# Figure 8: original triptych.
couleurs <- c(
  "Jamais ou presque"   = "#1f4e92",
  "Moins de la moitié"  = "#6baed6",
  "Dans la moitié"      = "#f4a460",
  "Plus de la moitié"   = "#e05c00",
  "Toujours ou presque" = "#c00000"
)

theme_commun <- theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

p1 <- ggplot(data_lang, aes(x = PVREAD_mean, y = IC173Q01JA, fill = IC173Q01JA)) +
  geom_boxplot() +
  scale_fill_manual(values = couleurs) +
  labs(title = "Lecture", fill = "Fréquence d'utilisation",
       x = "Notes en lecture", y = "Fréquence d'utilisation") +
  theme_commun

p2 <- ggplot(data_maths, aes(x = PVMATH_mean, y = IC173Q02JA, fill = IC173Q02JA)) +
  geom_boxplot() +
  scale_fill_manual(values = couleurs) +
  labs(title = "Mathématiques", fill = "Fréquence d'utilisation",
       x = "Notes en mathématiques", y = "Fréquence d'utilisation") +
  theme_commun

p3 <- ggplot(data_sc, aes(x = PVSCIE_mean, y = IC173Q03JA, fill = IC173Q03JA)) +
  geom_boxplot() +
  scale_fill_manual(values = couleurs) +
  labs(title = "Sciences", fill = "Fréquence d'utilisation",
       x = "Notes en sciences", y = "Fréquence d'utilisation") +
  theme_commun

p <- wrap_plots(p1, p2, p3, ncol = 1) +
  plot_layout(guides = "collect") &
  theme(
    legend.position = "bottom",
    axis.title.x = element_text(size = 11),
    axis.title.y = element_text(size = 11)
  ) +
  labs(x = "Note", y = "Fréquence d'utilisation")
ggsave("results/education_subjects.png", p, width = 11, height = 10, dpi = 300)

# Post-hoc comparisons.
print(tukey_maths) <- TukeyHSD(modele1)
print(tukey_maths)

print(tukey_sciences) <- TukeyHSD(modele2)
print(tukey_sciences)

print(tukey_lecture) <- TukeyHSD(modele3)
print(tukey_lecture)

