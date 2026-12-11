# STAT*6821 project: marginal versus joint clustering

Final report for STAT*6821 (Multivariate Statistics), University of Guelph.
A simulation study of when clustering two variables jointly recovers groups
that clustering each marginal distribution misses, comparing hierarchical
clustering, k-means and Gaussian mixture models.

The paper is `report/report.pdf`, built from `report/report.Rmd`.

## Layout

```
R/         helpers: data generation, clustering methods, study settings, plot theme
sim/       marginal_joint.R, the simulation, saving to results/
results/   saved simulation output (.rds)
plots/     one script per report figure, writing to figures/paper/
report/    the paper, its bibliography and the rendered PDF
```

## Reproducing the report

Run every script from the project root.

```sh
Rscript sim/marginal_joint.R
Rscript plots/fig_mj_design.R
Rscript plots/fig_mj_methods_joint.R
Rscript plots/fig_mj_detection.R
cd report && Rscript -e 'rmarkdown::render("report.Rmd")'
```

Rendering needs pandoc. If it is not on the PATH, point `RSTUDIO_PANDOC` at
the copy bundled with RStudio. Packages used are `mclust`, `MASS`,
`ggplot2`, `rmarkdown`, `knitr` and `rticles`.
