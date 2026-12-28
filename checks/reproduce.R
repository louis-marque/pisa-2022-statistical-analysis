# ENSAI PISA 2022 portfolio: selected original methods, re-run on the project data.
# Usage: Rscript R/reproduce.R /path/to/BDD_44v.rds
# The preserved Quarto sources are in original_sources/ (private review only).
# Base R implementation to avoid the original plotting-package dependencies.

args <- commandArgs(trailingOnly = TRUE)
path <- if (length(args)) args[1] else "data/BDD_44v.rds"
if (!file.exists(path)) stop("Provide the original BDD_44v.rds as the first argument.")
d <- readRDS(path)
activities <- setNames(paste0("IC177Q0", c(1,2,3,5,6), "JA_2"),
                       c("Video games","Social media","Other internet",
                         "Online messaging","Tutorials / podcasts"))
time_vars <- paste0("ST326Q0", 1:6, "JA")
hours <- c("<1 h", "1-3 h", "3-5 h", ">5 h")
missing <- "Non renseign\u00e9"
score <- d$moy_3_notes
stopifnot(all(c(activities, time_vars, "ST253Q01JA", "ICTRES", "moy_3_notes") %in% names(d)),
          is.numeric(score), all(is.finite(score)))
dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

# 1. Ownership of digital devices (original report, section 1).
ownership <- table(d$ST253Q01JA, useNA = "ifany")
ownership_out <- data.frame(category = names(ownership),
                            n = as.integer(ownership),
                            percent = as.numeric(100 * prop.table(ownership)))
write.csv(ownership_out, "results/device_ownership.csv", row.names = FALSE)
resource_cor <- cor(d$ICTRES, score, use = "complete.obs")
write.csv(data.frame(n = nrow(d), resource_correlation = resource_cor,
                     resource_complete_n = sum(complete.cases(d$ICTRES, score))),
          "results/data_overview.csv", row.names = FALSE)

# 2. Recreational activity — original Louis notebook and report section 2.2.
# Preserve the original category definitions and one-way ANOVA eta-squared.
# Also compute a sensitivity analysis excluding the explicit missing category.
eta_squared <- function(x, y, answered_only = FALSE) {
  keep <- !is.na(x) & is.finite(y)
  if (answered_only) keep <- keep & x != missing
  x <- factor(x[keep])
  y <- y[keep]
  fit <- aov(y ~ x)
  ss <- anova(fit)[["Sum Sq"]]
  c(n = length(y), eta_squared = ss[1] / sum(ss))
}
summary_activity <- do.call(rbind, lapply(seq_along(activities), function(i) {
  x <- as.character(d[[activities[i]]])
  all_resp <- eta_squared(x, score)
  answered <- eta_squared(x, score, TRUE)
  data.frame(activity = names(activities)[i], variable = unname(activities[i]),
             n_all = unname(all_resp["n"]), n_answered = unname(answered["n"]),
             missing_percent = 100 * mean(is.na(x) | x == missing),
             eta_squared_all = unname(all_resp["eta_squared"]),
             eta_squared_answered = unname(answered["eta_squared"]))
}))
write.csv(summary_activity, "results/activity_effect_sizes.csv", row.names = FALSE)
group_summary <- do.call(rbind, lapply(seq_along(activities), function(i) {
  x <- as.character(d[[activities[i]]])
  do.call(rbind, lapply(hours, function(h) {
    y <- score[!is.na(x) & x == h]
    data.frame(activity = names(activities)[i], daily_hours = h,
               n = length(y), mean_score = mean(y), median_score = median(y))
  }))
}))
group_summary$share_answered <- ave(group_summary$n, group_summary$activity,
                                    FUN = function(n) n/sum(n))
write.csv(group_summary, "results/activity_groups.csv", row.names = FALSE)

# Additional bivariate checks from the group report: one-way ANOVA and Tukey HSD
# for device use during lessons and the corresponding subject's score.
class_vars <- c(Reading="IC173Q01JA", Mathematics="IC173Q02JA", Science="IC173Q03JA")
score_vars <- c(Reading="PVREAD_mean", Mathematics="PVMATH_mean", Science="PVSCIE_mean")
class_tests <- list(); class_tukey <- list()
for (subject in names(class_vars)) {
  x <- as.character(d[[class_vars[subject]]])
  y_class <- d[[score_vars[subject]]]
  good <- !is.na(x) & x != missing & is.finite(y_class)
  model <- aov(y_class[good] ~ factor(x[good]))
  a <- anova(model)
  class_tests[[subject]] <- data.frame(subject=subject, n=sum(good),
                                       F_statistic=a[1,"F value"],
                                       p_value=a[1,"Pr(>F)"],
                                       eta_squared=a[1,"Sum Sq"]/sum(a[,"Sum Sq"]))
  t <- TukeyHSD(model)[[1]]
  class_tukey[[subject]] <- data.frame(subject=subject, comparison=rownames(t),
                                       difference=t[,1], lower=t[,2], upper=t[,3],
                                       adjusted_p=t[,4], row.names=NULL)
}
write.csv(do.call(rbind,class_tests), "results/classroom_anova.csv", row.names=FALSE)
write.csv(do.call(rbind,class_tukey), "results/classroom_tukey.csv", row.names=FALSE)

# 3. Multiple correspondence analysis (MCA), based on the original
# FactoMineR workflow. Equivalent unweighted complete-case indicator-matrix
# formulation; only five individual principal coordinates are retained.
mca <- function(x, ncp = 5L) {
  x <- as.data.frame(lapply(x, factor), check.names = FALSE)
  stopifnot(!anyNA(x), nrow(x) > 1)
  n <- nrow(x); q <- ncol(x)
  # One indicator per observed category; each row contains q ones.
  Z <- do.call(cbind, lapply(x, function(col) {
    out <- outer(as.integer(col), seq_len(nlevels(col)), "==") * 1
    colnames(out) <- levels(col)
    out
  }))
  p <- colMeans(Z)
  # Standardised correspondence-analysis matrix. Use the small cross-product
  # rather than forming an n-by-n distance matrix.
  S <- sweep(sweep(Z, 2, p, "-"), 2, sqrt(n * q * p), "/")
  rm(Z)
  eig <- eigen(crossprod(S), symmetric = TRUE)
  vals <- pmax(eig$values, 0)
  V <- eig$vectors[, seq_len(ncp), drop = FALSE]
  # Row masses are 1/n. Row principal coordinates = sqrt(n) S V.
  coords <- sqrt(n) * S %*% V
  list(coords = coords, percent = 100 * vals / sum(vals))
}
# Louis's activity MCA (five recreational variables; missing answers excluded).
act <- d[, unname(activities)]
keep_act <- complete.cases(act) & Reduce(`&`, lapply(act, function(x) x != missing))
mca_act <- mca(act[keep_act, , drop = FALSE])
write.csv(data.frame(axis = seq_along(mca_act$percent), inertia_percent = mca_act$percent),
          "results/recreational_mca_inertia.csv", row.names = FALSE)
rm(mca_act, act); invisible(gc())

# 4. Group project: six time-use variables, home device count and score quartile.
# Match the recoding in Rapport/kmeans.qmd rather than changing the bins.
time_map <- c("0 h"="0-2 h", "0-1 h"="0-2 h", "1-2 h"="0-2 h",
              "2-3 h"="2-4 h", "3-4 h"="2-4 h", "4-5 h"="5-7+ h",
              "5-6 h"="5-7+ h", "6-7 h"="5-7+ h", "+7 h"="5-7+ h")
group_data <- d[, c(time_vars, "ST253Q01JA")]
keep <- complete.cases(group_data) &
  Reduce(`&`, lapply(group_data, function(x) x != missing))
group_data <- group_data[keep, , drop = FALSE]
for (v in time_vars) group_data[[v]] <- unname(time_map[as.character(group_data[[v]])])
y <- score[keep]
# dplyr::ntile convention: stable ordering, larger buckets first.
n <- length(y); sizes <- rep(n %/% 4L, 4L)
if (n %% 4L) sizes[seq_len(n %% 4L)] <- sizes[seq_len(n %% 4L)] + 1L
quartile <- integer(n); quartile[order(y, seq_along(y))] <- rep(seq_len(4L), sizes)
group_data$score_quartile <- factor(quartile, labels = paste0("Q",1:4))
m <- mca(group_data)
write.csv(data.frame(axis = seq_along(m$percent), inertia_percent = m$percent),
          "results/group_mca_inertia.csv", row.names = FALSE)

# Original source shows seed 123 with one start. A separate deterministic
# multi-start run chooses the lowest within-cluster sum of squares; unlike
# the report's stated 1,000-run centroid averaging, it is fully specified.
set.seed(123)
km <- kmeans(m$coords, centers = 3, nstart = 10, iter.max = 100)
means <- tapply(y, km$cluster, mean)
sizes <- table(km$cluster)
ord <- order(means, decreasing = TRUE)
clusters <- data.frame(profile_rank = seq_along(ord), n = as.integer(sizes[ord]),
                       mean_score = unname(means[ord]))
write.csv(clusters, "results/cluster_rerun.csv", row.names = FALSE)

# 5. Portable, English-language representations of the verified results.
palette <- c("#2C7BB6","#79B5D3","#E9AD63","#C65946")
png("figures/activity_distribution.png", 1440, 850, res = 150)
par(mar=c(5,10,4,2), las=1, family="sans")
shares <- matrix(group_summary$share_answered, nrow=4)
barplot(shares[,5:1], horiz=TRUE, col=palette, border=NA, xlim=c(0,1.02),
        names.arg=rev(names(activities)), axes=FALSE, main="Daily time by recreational activity")
axis(1, at=seq(0,1,.25), labels=paste0(seq(0,100,25),"%"))
legend("bottom", inset=c(0,-.27), legend=hours, fill=palette, horiz=TRUE,
       bty="n", xpd=NA, cex=.9)
mtext("Share of students who answered the corresponding item", side=1, line=2.2, cex=.8)
dev.off()

png("figures/tutorial_score_density.png", 1260, 800, res=150)
par(mar=c(6.6,6.2,4,2), mgp=c(3.3,1,0), las=1, family="sans")
x <- as.character(d[[activities[5]]])
dens <- lapply(hours, function(h) density(score[x==h], from=100, to=850, adjust=1.1))
plot(dens[[1]], xlim=c(100,850), ylim=c(0,max(sapply(dens,function(z) max(z$y)))*1.1),
     col=palette[1], lwd=3, main="Tutorials and podcasts: score distributions",
     xlab="Exploratory composite score", ylab="Density")
for(i in 2:4) lines(dens[[i]], col=palette[i], lwd=3)
legend("topright", legend=hours, col=palette, lwd=3, bty="n", title="Daily use")
mtext("Missing answers excluded; unweighted descriptive comparison.", 1, line=5.1, cex=.75)
dev.off()

png("figures/effect_size_sensitivity.png", 1440, 820, res=150)
par(mar=c(6.8,10,4,2), las=1, family="sans")
b <- rbind(summary_activity$eta_squared_all, summary_activity$eta_squared_answered)
barplot(b[,5:1], beside=TRUE, horiz=TRUE, names.arg=rev(names(activities)),
        col=c("#8093A6","#246F90"), border=NA, xlim=c(0,.15), xlab="",
        main="Effect sizes depend on missing responses")
mtext("Eta-squared", 1, line=2.4)
legend("bottom", inset=c(0,-.34), legend=c("Missing as a category","Answered only"),
       fill=c("#8093A6","#246F90"), horiz=TRUE, bty="n", xpd=NA, cex=.9)
dev.off()

png("figures/cluster_projection.png", 1260, 920, res=150)
par(mar=c(5,5,4,2), las=1, family="sans")
set.seed(42); sample_idx <- sample(seq_len(nrow(m$coords)), min(25000,nrow(m$coords)))
rank_id <- match(km$cluster, ord)
clrs <- c("#286E91","#CB8844","#728D76")
plot(m$coords[sample_idx,1:2], col=adjustcolor(clrs[rank_id[sample_idx]], alpha.f=.25),
     pch=16, cex=.43, xlab=sprintf("Dimension 1 (%.1f%%)", m$percent[1]),
     ylab=sprintf("Dimension 2 (%.1f%%)", m$percent[2]),
     main="Three-cluster solution on MCA coordinates")
points(km$centers[ord,1:2], pch=21, bg=clrs, col="black", cex=2)
legend("topright", legend=paste0("Profile ",1:3," | mean ",round(clusters$mean_score,1)),
       col=clrs, pch=16, bty="n")
mtext("25,000 points shown; model fitted on all complete cases.", 1, line=4, cex=.8)
dev.off()
cat("Records:", nrow(d), "\nMCA complete cases:", n, "\nFirst two axes:", sum(m$percent[1:2]), "%\n")
print(summary_activity)
print(clusters)
