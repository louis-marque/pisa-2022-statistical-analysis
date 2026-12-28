# Digital Device Use and Academic Performance

**ENSAI — First-year group statistics project (2025–2026) | R | OECD PISA 2022**

An exploratory study of the relationship between digital device use and academic performance based on 613,744 student records in the team's prepared dataset.

We investigated device ownership, educational and recreational screen time, and profiles of students using descriptive statistics, bivariate comparisons, ANOVA, multiple correspondence analysis (MCA), and K-means clustering.

## My contribution

I contributed to variable selection, statistical analysis and report writing. My main contribution was the bivariate study of recreational digital activities: video games, social media, internet use, messaging, and tutorials/podcasts. I also explored multivariate relationships between these activities. The other analyses below are team work, not individual achievements.

## Selected analyses and original results

### 1. Recreational digital activities

The team compared daily usage categories and the distribution of composite academic scores, using stacked proportions, density plots, and ANOVA with eta-squared as an effect-size measure.

![Daily activity distribution — original report, figure 9](figures/diagramme_activites_numeriques.png)

![Academic score density by time spent on tutorials and podcasts — original report, figure 10](figures/densites_tutoriels_podcasts_notes.png)

[Full density plot from the report appendix](figures/densites_activites_numeriques_notes.png) · [R analysis](analysis/03_recreational_use.R)

### 2. Device ownership and educational use

The team investigated access to devices at home and screen use during schoolwork, comparing academic scores by frequency of use in reading, mathematics and science. The analyses included Cramér's V, ANOVA and Tukey post-hoc comparisons.

![Distribution of device ownership — original report, figure 1](figures/BarplotQteAppareils.jpeg)

[Screen time boxplots (figure 7)](figures/boxplots_temps_travail_uniforme.png) · [Subject-specific boxplots (figure 8)](figures/boxplots_mieux.png)

[R: device access](analysis/01_device_access.R) · [R: educational use](analysis/02_educational_use.R)

### 3. Multivariate analysis

Multiple correspondence analysis combined device ownership, screen-time categories and performance quartiles. The first two axes explained approximately 23% of inertia.

![MCA variable categories — original report, figure 13](figures/ACM_partie_3.png)

K-means on the first five MCA dimensions produced three profiles, with the following mean composite scores in the original report:

| Profile | Mean score |
| --- | ---: |
| 1 | 506.9 |
| 2 | 433.9 |
| 3 | 408.5 |

![K-means — original report, figure 15](figures/kmeans2.png)

[R: MCA](analysis/04_mca.R) · [R: recovered K-means notebook](analysis/05_kmeans.R)

Performance quartiles were active variables in the MCA, so these differences are descriptive, not independent predictive validation.

## Code and reproducibility

This repository is a selected portfolio edition, not a copy of the development workspace. The five R scripts extract the relevant original Quarto code; file paths, plot saving and minor presentation details were organised for standalone use. The images displayed above are the actual files embedded in the final group report, not regenerated illustrations.

| Script | Original source | Scope |
| --- | --- | --- |
| `01_device_access.R` | `Rapport/RapportMalo.qmd` | Ownership proportions and Cramér's V |
| `02_educational_use.R` | `Rapport/rapportMathis.qmd` | Educational screen time, ANOVA, Tukey, boxplots |
| `03_recreational_use.R` | `Rapport/RapportLouis.qmd` | Stacked proportions, ANOVA, eta-squared, densities |
| `04_mca.R` | `QUARTO/romain.qmd` | Original recoding, MCA and visualisation |
| `05_kmeans.R` | `Rapport/kmeans.qmd` | Recovered single-start K-means and cluster means |

Run from the root with the original prepared RDS files in an authorised local directory:

```r
install.packages(c("dplyr", "tidyr", "ggplot2", "scales", "reshape2",
                   "patchwork", "lsr", "FactoMineR", "factoextra",
                   "forcats", "tibble", "ggrepel", "corrplot"))
```

```bash
Rscript analysis/03_recreational_use.R /path/to/data
```

Other scripts use the same directory argument. Generated graphics are written to `results/`, leaving the original figures intact. See [data instructions](data/README.md).

The final Quarto report embedded static images made during the analysis; its compilation alone does not reproduce those analyses. Exact final plotting code could not be located for every figure: the single tutorial density panel is derived from the team's original five-panel code; some plot styling differs. The recovered K-means notebook uses one seeded start, whereas the final report describes averaging centroids over 1,000 runs. It is not claimed to reproduce the exact published clusters. All five extracted scripts passed R syntax checks; the required external packages were not available for a full execution of these extracts.

## Limitations

This was an exploratory student project. Associations do not establish causality. Missing responses, socioeconomic factors and country differences may affect results. The exploratory score averages plausible values at student level and does not apply the survey weights; this is not the OECD procedure for population-level proficiency inference.

## Credits and data

Original group report: *Les liens entre les écrans et les performances scolaires*, ENSAI 2025–2026.

**Team:** Malo Deniard, Mathis Ledo, Louis Marque and Romain Normand.

Academic supervisor: Louis Gerville-Reache.

- [OECD PISA 2022 database](https://www.oecd.org/en/data/datasets/pisa-2022-database.html)
- [OECD PISA analysis methodology](https://www.oecd.org/en/about/programmes/pisa/how-to-prepare-and-analyse-the-pisa-database.html)

Portfolio edition of a collaborative academic project, shared with the agreement of the team. The original course data are not included.
