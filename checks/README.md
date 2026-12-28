# Optional reproducibility checks

These checks were added after the original 2025–2026 project; they do not
replace the original R/Quarto work. They rerun selected statistics on the
original prepared data and separate the missing-category sensitivity
calculation from the original results.

From the repository root:

```bash
Rscript checks/reproduce.R /path/to/BDD_44v.rds
Rscript checks/check_outputs.R
```

The base-R MCA and ten-start K-means verification gave 22.8% inertia on
the first two axes and cluster means of 506.3, 433.9 and 407.8. The original
report gave 506.9, 433.9 and 408.5. This is a separate verification, not an
exact reconstruction of the reported 1,000-run centroid-averaging protocol.

The checks were executed on 613,744 original records with R 4.5.0.
Generated `results/` contains aggregate summaries.
