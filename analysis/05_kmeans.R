# K-means (original team notebook, Rapport/kmeans.qmd)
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

# This is the recovered single-start implementation, not the 1000-run
# Cluster IDs are converted to a factor for the plot only.
# centroid-averaging protocol described in the final report.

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

data <- data %>%
  filter(if_all(everything(), ~ .x != "Non renseigné"))

data <- data %>%
  mutate(
    moy_3_notes_q = ntile(moy_3_notes, 4),
    moy_3_notes_q = factor(
      moy_3_notes_q,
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


quanti_sup_vars <- c("moy_3_notes")
quanti_sup_idx <- match(quanti_sup_vars, names(data))

names(data)[names(data) == "ST326Q01JA"] <- "École travail"
names(data)[names(data) == "ST326Q02JA"] <- "Soir travail"
names(data)[names(data) == "ST326Q03JA"] <- "WE travail"
names(data)[names(data) == "ST326Q04JA"] <- "École loisir"
names(data)[names(data) == "ST326Q05JA"] <- "Soir loisir"
names(data)[names(data) == "ST326Q06JA"] <- "WE loisir"
names(data)[names(data) == "ST253Q01JA"] <- "Nb écrans"

acm <- MCA(
  data,
  quanti.sup = quanti_sup_idx,
  graph = FALSE
)

coords <- acm$ind$coord
set.seed(123)

km <- kmeans(coords, centers = 3) 
clusters <- km$cluster

p <- fviz_mca_ind(acm,
             habillage = factor(clusters),
             palette = "jco",
             label="none",
             addEllipses = TRUE,
             alpha.ind = 0.1)

ggsave("results/kmeans_recovered.png", p, width = 8, height = 6, dpi = 300)
data$cluster <- km$cluster
moyennes <- data %>% group_by(cluster) %>% summarise(mean(as.numeric(as.character(moy_3_notes)), na.rm=TRUE))
print(moyennes)
