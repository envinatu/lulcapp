# MapBiomas LULC Analysis

This project documents an end-to-end analysis of land-use and land-cover (LULC) dynamics, from acquiring annual MapBiomas rasters and preparing the study area to calculating coverage and transitions, creating maps and Sankey diagrams, and exploring the outputs in a Shiny application. 

Annual MapBiomas classifications are obtained through Google Earth Engine and exported as GeoTIFFs; the scripts in this repository do not automate source-raster acquisition. The current scripts use a prepared study-area polygon. 

## Analysis and processing scripts

[`lulc_1.0.0.qmd`](code/lulc_1.0.0.qmd) documents four scripts:

1. **Script 1 — Clip annual rasters.** This Python script reprojects the supplied study-area polygon to each raster's CRS and clips the annual GeoTIFFs. The compressed outputs are intermediate inputs to Scripts 2 and 3.
2. **Script 2 — Encode temporal transitions.** This Python script pairs clipped rasters for selected annual, five-year, ten-year, or first-to-last comparisons. Each valid transition is encoded as `(initial class ID × 100) + final class ID`; class IDs must be between 1 and 99. Zero-valued cells remain zero.
3. **Script 3 — Calculate annual coverage.** This R script counts pixels by class and calculates mapped area and within-year area share. It exports `LULC_coverage.xlsx` and, when selected, thematic maps.
4. **Script 4 — Summarize transitions.** This R script calculates pixel counts, mapped areas, and area shares for each class-to-class transition. When selected, it exports endpoint maps and static Sankey-style alluvial diagrams, together with `LULC_transitions.xlsx`.

Run Script 1 before Scripts 2 and 3. Run Script 4 after Script 2. Paths in the QMD are relative to the project root.

The QMD code chunks are marked `eval: false`, so rendering documents the scripts but does not execute them. To run selected scripts during rendering, enable evaluation for the relevant chunks. Alternatively, run the code in the corresponding Python or R environment.

## Analytical outputs and interpretation

The scripts quantify class persistence and conversion over selected periods. These are descriptive measures derived from the classified rasters; they do not constitute an independent thematic-accuracy assessment or establish the causes of mapped change.

Script 3's `LULC_coverage.xlsx` supplies the app's Coverage panel. Script 4's `LULC_transitions.xlsx` supplies its Transitions panel. The app also displays pre-rendered map images in Map Viewer; it reads these derived products but does not run raster processing or statistical calculations. The clipped annual rasters and encoded transition rasters are intermediate processing files, not app inputs. Place workbooks, optional PNG maps, and the matching `col_lulc.clr` in the collection folders described under [Data layout](#data-layout).

## Run the Shiny app

The Shiny application is implemented in [`app.r`](app.r). It provides Coverage, Transitions, and Map Viewer panels for exploring data by study area and collection. This repository contains the development version; the stable application is available at [LULC App](https://envinatu-lulcapp.share.connect.posit.cloud/).

Install the app's R packages, then start it from the app directory:

```r
shiny::runApp()
```

To render the QMD, install Quarto, Python/Jupyter, R, and the analysis packages.


Record the source collection, spatial resolution, CRS, software versions, and package versions used for each analysis. 

## Custom data

The default directory is `lulc/` in the app folder. Select **Custom** to load a ZIP from your computer. It must contain a top-level `lulc/` directory with the structure shown below. You can switch between **Default** and the loaded ZIP without uploading again. The ZIP is replaced only when another valid ZIP is loaded and is removed when the session ends.

## Data layout

Place app-ready data under `lulc/`. Each study area can contain multiple collection folders. Each collection requires its matching color legend; workbooks and maps may be omitted when unavailable.

```text
custom-data.zip
└── lulc/
    └── <Study area>/
        └── <Collection name>/
            ├── col_lulc.clr
            ├── coverage/
            │   ├── LULC_coverage.xlsx
            │   └── *.png
            └── transitions/
                ├── LULC_transitions.xlsx
                └── *.png
```

The ZIP layout must match the default `lulc/` data directory. The app displays a no-data message when a workbook or map is unavailable. Coverage workbooks use `Year`, `Category`, `Area_KM2`, and `Percentage` (with optional `ID`). Transition workbooks use `Transition_Period`, `Category_Y1`, `Category_Y2`, and `Area_KM2`, with optional `ID_Y1` and `ID_Y2`.
