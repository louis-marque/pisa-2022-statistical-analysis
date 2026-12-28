# Regression checks for the original 613,744-record project dataset.
# Run after R/reproduce.R from the repository root.
overview <- read.csv("results/data_overview.csv")
activity <- read.csv("results/activity_effect_sizes.csv")
ownership <- read.csv("results/device_ownership.csv")
mca <- read.csv("results/group_mca_inertia.csv")
cl <- read.csv("results/cluster_rerun.csv")
groups <- read.csv("results/activity_groups.csv")
stopifnot(overview$n == 613744L,
          abs(overview$resource_correlation - 0.4168114) < 1e-6,
          sum(ownership$n) == overview$n,
          abs(sum(ownership$percent) - 100) < 1e-8,
          nrow(activity) == 5,
          max(abs(activity$eta_squared_all-c(.0950823,.1089769,.0977540,.1121623,.1264382))) < 1e-6,
          all(activity$eta_squared_answered < activity$eta_squared_all),
          all(abs(tapply(groups$share_answered, groups$activity, sum) - 1) < 1e-8),
          abs(sum(mca$inertia_percent[1:2]) - 22.80322) < 1e-4,
          sum(cl$n) == 499803L,
          all(abs(cl$mean_score - c(506.9,433.9,408.5)) < 3),
          nrow(read.csv("results/classroom_anova.csv")) == 3)
cat("All regression checks passed.\n")
