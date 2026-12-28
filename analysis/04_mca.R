# Multiple correspondence analysis (Romain, QUARTO/romain.qmd)
# Original team analysis; selected sections only.
# Run from the repository root: Rscript analysis/<script>.R [data_directory]

library(FactoMineR)
library(factoextra)
library(dplyr)
library(forcats)
library(ggplot2)
library(grid)
library(tibble)
library(ggrepel)

args <- commandArgs(trailingOnly = TRUE)
data_dir <- if (length(args)) args[1] else "data"
dir.create("results", showWarnings = FALSE)
data <- readRDS(file.path(data_dir, "BDD_44v.rds"))

data <- data %>%
  select(
    ST326Q01JA,
    ST326Q02JA,
    ST326Q03JA,
    ST326Q04JA,
    ST326Q05JA,
    ST326Q06JA,
    ST253Q01JA,
    moy_3_notes
  )

data <- 
  data %>% mutate(moy_3_notes_quanti = moy_3_notes)

names(data)[names(data) == "moy_3_notes_quanti"] <- "Note moyenne"

data <- data %>%
  filter(if_all(everything(), ~ .x != "Non renseigné"))

data <- data %>%
  mutate(
    moy_3_notes = ntile(moy_3_notes, 4),
    moy_3_notes = factor(
      moy_3_notes,
      levels = 1:4,
      labels = c("Q1", "Q2", "Q3", "Q4")
    )
  )

data <- data %>%
  mutate(
    across(
      c(
        ST326Q01JA,
        ST326Q02JA,
        ST326Q03JA,
        ST326Q04JA,
        ST326Q05JA,
        ST326Q06JA
      ),
      ~ fct_recode(
        .x,
        "0-2 h" = "0 h",
        "0-2 h" = "0-1 h",
        "0-2 h" = "1-2 h",
        "2-4 h" = "2-3 h",
        "2-4 h" = "3-4 h",
        "5-7+ h" = "4-5 h",
        "5-7+ h" = "5-6 h",
        "5-7+ h" = "6-7 h",
        "5-7+ h" = "+7 h"
      )
    )
  )

data <- data %>%
  mutate(
    ST253Q01JA = fct_recode(
      ST253Q01JA,
      "0 à 2 écrans" = "0-2",
      "3 à 5 écrans" = "3-5",
      "6 à 10 écrans" = "6 - 10",
      "plus de 11 écrans" = "11 +"
    )
  )

names(data)[names(data) == "ST326Q01JA"] <- "École travail"
names(data)[names(data) == "ST326Q02JA"] <- "Soir travail"
names(data)[names(data) == "ST326Q03JA"] <- "WE travail"
names(data)[names(data) == "ST326Q04JA"] <- "École loisir"
names(data)[names(data) == "ST326Q05JA"] <- "Soir loisir"
names(data)[names(data) == "ST326Q06JA"] <- "WE loisir"
names(data)[names(data) == "ST253Q01JA"] <- "Nb écrans"

quanti_sup_idx <- match("Note moyenne", names(data))

acm <- MCA(
  data,
  quanti.sup = quanti_sup_idx,
  graph = FALSE
)

print(acm$eig)

# Figure 13: variable categories.
cos2_actifs <- rowSums(acm$var$cos2[, 1:2])
labels_actifs <- rownames(acm$var$coord)

p <- fviz_mca_var(
  acm,
  select.var = list(name = labels_actifs),
  repel = TRUE,
  col.var = cos2_actifs,
  gradient.cols = c("#D9D9D9", "#F4A261", "#9D0208"),
  labelsize = 4,
  pointsize = 1
) +
  labs(
    color = "Cos2"
  )

p_final <- p
ggsave(
  "results/ACM_partie_3.png",
  plot = p_final,
  width = 11,
  height = 9
)

# Figure 14: individuals.
p_ind <- fviz_mca_ind(
  acm,
  habillage = "moy_3_notes",
  palette = c("#2C7BB6", "#ABD9E9", "#FDAE61", "#D7191C"),
  addEllipses = TRUE,
  ellipse.type = "confidence",
  alpha.ind = 0.5,
  pointsize = 1.8,
  label = "none",
  repel = FALSE
) +
  labs(
    title = "ACM – Représentation des individus",
    color = "Quartiles des notes"
  ) +
  guides(fill = "none") +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )

p_ind

ggsave(
  "results/ACM_ind_partie_3.png",
  plot = p_ind,
  width = 11,
  height = 9
)
