# Cleaned equivalent of Louis's original Quarto workflow (save_louis.qmd
# and the recreational section of RapportLouis.qmd).
# Run: Rscript R/recreational_original.R /path/to/BDD_44v.rds
# The exact historical notebooks remain in the private source archive.

library(dplyr)
library(tidyr)
library(ggplot2)
library(FactoMineR)
library(factoextra)

args <- commandArgs(trailingOnly = TRUE)
path <- if (length(args)) args[1] else "data/BDD_44v.rds"
if (!file.exists(path)) stop("Provide BDD_44v.rds as the first argument.")
data_44 <- readRDS(path)
vars <- c("IC177Q01JA_2", "IC177Q02JA_2", "IC177Q03JA_2",
          "IC177Q05JA_2", "IC177Q06JA_2")
labels_vars <- setNames(c("Video games","Social media","Other internet",
                          "Online messaging","Tutorials / podcasts"), vars)
ordre_heures <- c("<1 h","1-3 h","3-5 h",">5 h")
pal_heures <- setNames(c("#56B4E9","#009E73","#E69F00","#D55E00"), ordre_heures)
missing <- "Non renseign\u00e9"
dir.create("figures", showWarnings = FALSE)

# Original stacked bars: proportions among recorded answers to each item.
long <- data_44 %>%
  select(moy_3_notes, all_of(vars)) %>%
  pivot_longer(all_of(vars), names_to = "activity", values_to = "hours") %>%
  filter(!is.na(hours), hours != missing) %>%
  mutate(hours = factor(hours, levels = ordre_heures),
         activity = factor(activity, levels = vars, labels = labels_vars))
p <- ggplot(long, aes(x = activity, fill = hours)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  coord_flip() +
  scale_fill_manual(values = pal_heures) +
  labs(x = NULL, y = "Share of answered items", fill = "Time/day") +
  theme_minimal(base_size = 12)
ggsave("figures/original_activity_distribution.png", p, width = 8, height = 4)

# Original recreational MCA: the five variables, with missing answers excluded.
vars_mca <- data_44 %>%
  select(all_of(vars)) %>%
  filter(if_all(everything(), ~ !is.na(.x) & .x != missing)) %>%
  mutate(across(everything(), factor))
res_mca <- MCA(vars_mca, graph = FALSE)
p_mca <- fviz_mca_var(res_mca, axes = c(1,2), geom = c("point","text"),
                     label = "all", labelsize = 5, pointsize = 2,
                     col.var = "cos2", select.var = list(cos2 = .20),
                     theme = "minimal", repel = TRUE, title = "")
ggsave("figures/original_recreational_mca.png", p_mca, width = 8, height = 6)

# Original one-way ANOVA effect sizes; preserve the missing-response category.
# In a one-factor ANOVA, eta-squared = between-group SS / total SS.
effect <- function(v) {
  model <- aov(reformulate(v,"moy_3_notes"), data = data_44)
  ss <- anova(model)[["Sum Sq"]]
  ss[1]/sum(ss)
}
print(setNames(vapply(vars, effect, numeric(1)), labels_vars))

# Density comparison, using the same four daily-use bins.
p_density <- ggplot(long, aes(x = moy_3_notes, colour = hours, fill = hours)) +
  geom_density(alpha = .18, linewidth = .8, adjust = 1.1) +
  facet_wrap(~activity, ncol = 2) +
  scale_colour_manual(values = pal_heures) +
  scale_fill_manual(values = pal_heures) +
  labs(x = "Exploratory composite score", y = "Density", colour = "Time/day",
       fill = "Time/day") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")
ggsave("figures/original_activity_densities.png", p_density,
       width = 10, height = 8)
