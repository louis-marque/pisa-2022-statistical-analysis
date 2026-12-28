# Digital Device Use and Academic Performance

**ENSAI — First-year group statistics project (2025–2026)**

An exploratory statistical study of the relationship between digital device use and academic performance, based on the OECD PISA 2022 survey. Our study used a prepared dataset of 613,744 student records.

## The project

We investigated three questions:

- How is access to digital devices at home associated with academic performance?
- How do educational and recreational screen use relate to student scores?
- Can we identify distinct profiles of students using multivariate methods?

Our approach combined exploratory data analysis, bivariate comparisons, ANOVA, multiple correspondence analysis (MCA) and K-means clustering in R.

## My contribution

I contributed to the selection of variables, the statistical analyses and the written report. I focused particularly on the bivariate analysis of recreational activities (video games, social media, internet use, messaging and tutorials/podcasts), including distributions by daily screen time and associations with academic scores. I also explored multiple correspondence analysis of these activities.

The original Quarto notebook I worked on is preserved in [analysis/save_louis.qmd](analysis/save_louis.qmd).

### Recreational screen use

![Distribution of daily recreational screen time](figures/activity_distribution.png)

The share of time spent on digital devices varies considerably by activity. The figure excludes missing answers.

![Score density by daily time watching tutorials or listening to podcasts](figures/tutorial_score_density.png)

The distribution of academic scores differed between reported usage categories. In the original one-way ANOVA, the effect sizes (eta-squared) were approximately 0.10–0.13 when missing answers were treated as a category. The two figures above have been regenerated from the original prepared R data using the original category definitions.

### Multivariate analysis — team results

The group applied MCA to device ownership, screen-time categories and performance quartiles. The first two components explained approximately 23% of inertia.

K-means on the first five MCA dimensions produced three profiles, with the following mean composite scores in the original report:

| Profile | Mean score |
| --- | ---: |
| 1 | 506.9 |
| 2 | 433.9 |
| 3 | 408.5 |

Performance quartiles were included in the MCA, so these differences are descriptive, not independent predictive validation.

## Repository

- `analysis/save_louis.qmd`: original Quarto notebook, unchanged.
- `analysis/recreational_activities.R`: lightly organised R version of the recreational analysis, preserving the original methods and libraries.
- `figures/`: selected figures regenerated from the prepared dataset.
- `checks/`: optional later verification scripts, separate from the original project.

The original workflow used R, dplyr, tidyr, ggplot2, FactoMineR, factoextra and Quarto.

To run the organised script, use the authorised local copy of `BDD_44v.rds`:

```bash
Rscript analysis/recreational_activities.R /path/to/BDD_44v.rds
```

The dataset is not distributed in this repository. See [data instructions](data/README.md). The optional verification uses base R and was tested on the original RDS; the package-based reorganised script has been syntax-checked only.

## Limitations

This was an exploratory student project. The analyses do not establish causal relationships. Missing responses, socioeconomic factors and country differences may affect the results. The exploratory score averages plausible values at student level and calculations do not account for survey weights; this is not the OECD procedure for population-level proficiency inference.

## Credits and data

Original group report: *Les liens entre les écrans et les performances scolaires*, ENSAI 2025–2026.

**Team:** Malo Deniard, Mathis Ledo, Louis Marque and Romain Normand.

Academic supervisor: Louis Gerville-Reache.

- [OECD PISA 2022 database](https://www.oecd.org/en/data/datasets/pisa-2022-database.html)
- [OECD PISA analysis methodology](https://www.oecd.org/en/about/programmes/pisa/how-to-prepare-and-analyse-the-pisa-database.html)

This is a private portfolio draft of a collaborative academic project. It is not a replacement for the original group repository. Publication and reuse of collective material require agreement from the team.
