# project-8
Group 8 Project for DSCI445 @ CSU
Group Cal, Caden, River, Abdullah

# Can Satellite Observations Distinguish High-Intensity Wildfires?

DSCI 445 group project (Group 8). We use NASA FIRMS VIIRS 375 m detections in California (2019-2024) to predict which detections are high-intensity (FRP of 34 MW or more, the top 10%). We compare a time-only baseline logistic model, a spatial logistic model that adds neighbor features, and KNN, using random and spatial-block 5-fold cross-validation.

## Repository breakdown

- `analysis/paper.Rmd`: the paper (PDF output)
- `analysis/slides.Rmd`: the presentation slides (Beamer PDF output)
- `analysis/*.png`: figures used by the slides
- `R/01_download_firms.R`: downloads the raw FIRMS data
- `R/02_clean.R`: filters to California and builds the high-intensity label
- `data/processed/firms_ca_clean.csv.gz`: cleaned data

## Required Packages

- A LaTeX installation for PDF output. If needed, run in R: `install.packages("tinytex"); tinytex::install_tinytex()`, then restart RStudio.
- Additional R packages. Install once:

```r
install.packages(c("readr", "dplyr", "ggplot2", "maps", "RANN", "pROC","tidyr", "gridExtra", "sf", "rmarkdown", "knitr"))
```

## Reproducing our paper

1. Clone the repo and open `project-8.Rproj` in RStudio.
2. Open `analysis/paper.Rmd` and click **Knit**

The paper reads `data/processed/firms_ca_clean.csv.gz`, which is in the repo. The knit also runs the KNN and spatial-block cross-validation chunks, so a full knit can take several minutes.

## Reproducing our slides

1. Open `analysis/slides.Rmd` and click **Knit** (or run `rmarkdown::render("analysis/slides.Rmd")`).

The slides use saved PNG figures in `analysis/`, so they knit without the data. The figures were produced by the chunks in `analysis/paper.Rmd`. To regenerate them, knit the paper, then export the plots you want.

