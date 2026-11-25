# LULC Shiny App

An interactive Shiny application for exploring land-use and land-cover (LULC) coverage, transitions, and map images by study area and collection.

This repository contains the development version. 

The stable version for High Andean Peru project is available at https://envinatu-lulcapp.share.connect.posit.cloud.

## Run the app

Install the required R packages, then start the app from its directory:

```r
install.packages(c("shiny", "readxl", "ggplot2", "plotly", "dplyr", "tidyr", "scales"))
shiny::runApp()
```

For map downloads with a footer, install `magick` or `png`:

```r
install.packages("png")
```

## Data layout

Place data under `lulc/`. Each collection has its own color legend and may omit workbooks or maps when they are unavailable.

```text
lulc/
└── <Study area>/
    └── Collection 3 of MapBiomas Peru/
        ├── col_lulc.clr
        ├── coverage/
        │   ├── LULC_coverage.xlsx
        │   └── *.png
        └── transitions/
            ├── LULC_transitions.xlsx
            └── *.png
```

Coverage workbooks use `Year`, `Category`, `Area_KM2`, and `Percentage` (with optional `ID`). Transition workbooks use `Transition_Period`, `Category_Y1`, `Category_Y2`, and `Area_KM2` (with optional `ID_Y1` and `ID_Y2`).
