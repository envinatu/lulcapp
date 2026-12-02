# LULC Shiny App

An interactive Shiny application for exploring land-use and land-cover (LULC) coverage, transitions, and map images by study area and collection.

This repository contains the development version. The stable version is available at [LULC App](https://envinatu-lulcp.share.connect.posit.cloud/).

## Run the app

Install the required R packages, then start the app from its directory:

```r
install.packages(c("shiny", "readxl", "ggplot2", "plotly", "dplyr", "tidyr", "scales"))
shiny::runApp()
```

## Reproducible processing workflows

[`lulc_0.2.0.qmd`](lulc_0.2.0.qmd) documents four workflows:

1. Clip annual rasters to the supplied study-area boundary.
2. Generate encoded transitions from the clipped rasters.
3. Calculate annual coverage statistics and, when selected, thematic maps from the clipped rasters.
4. Calculate transition statistics, maps, and alluvial diagrams from the transition rasters.

Run workflow 1 before workflows 2 and 3, then run workflow 4 after workflow 2. Paths in the QMD are relative to the project root. The current paths, year selections, and class mappings are configured for the dataset described in the document; retain them to reproduce that workflow. For another dataset, update the relevant input/output paths, raster filename prefixes or patterns, matching CLR, and collection-specific class IDs. Keep each producer's output naming convention synchronized with the next workflow's input pattern.

To execute the QMD workflows, use Quarto with Python/Jupyter and R installed. Install the analysis dependencies in addition to the app dependencies:

```sh
python -m pip install jupyter numpy rasterio geopandas shapely
```

```r
install.packages(c("terra", "sf", "tmap", "openxlsx", "dplyr", "ggplot2", "ggalluvial", "cowplot", "writexl"))
```

The transition encoding requires class IDs from 1 to 99. Record the source collection, spatial resolution, CRS, software versions, and package versions used for each analysis.

Depending on the selected output options, the workflows write workbooks and map images to their configured analysis directories. To use those products in the app, place the coverage workbook and any generated maps in the selected collection's `coverage/` folder, and the transition workbook and generated maps in its `transitions/` folder, alongside the matching `col_lulc.clr` file.

### Inputs and app-facing outputs

- Workflow 1 takes annual classified GeoTIFFs and a prepared study-area polygon. Its clipped GeoTIFFs are intermediate inputs to workflows 2 and 3.
- Workflow 2 takes the clipped annual rasters and writes encoded transition GeoTIFFs for workflow 4.
- Workflow 3 takes the clipped rasters, study-area boundary, and matching CLR. `LULC_coverage.xlsx` supplies the app's Coverage panel; classification-map PNGs, when generated, can be placed in Map Viewer data.
- Workflow 4 takes transition rasters, the matching CLR, and the boundary for map context. `LULC_transitions.xlsx` supplies the app's interactive Transitions panel; endpoint-map PNGs can be placed in Map Viewer data. The exported Sankey figure is a static analysis product.

## Custom data

The default directory remains `lulc/` in the app folder. Select **Custom** to upload a ZIP from your computer. The ZIP must contain a top-level `lulc/` directory with the same structure shown below. You can switch between **Default** and the loaded ZIP without re-uploading; the ZIP is replaced only when another valid ZIP is loaded and removed when the session ends. The default upload limit is 512 MB and the extracted-size limit is 4,096 MB; configure `LULC_MAX_UPLOAD_MB` and `LULC_MAX_EXTRACTED_MB` to change them.

For map downloads with a footer, install `magick` or `png`:

```r
install.packages("png")
```

## Data layout

Place data under `lulc/`. Each collection has its own color legend and may omit workbooks or maps when they are unavailable.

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

The ZIP layout must match the default `lulc/` data directory. Each study area may contain multiple collection folders. Maps and workbooks can be omitted when unavailable; the app will show a no-data message for the affected view.

Coverage workbooks use `Year`, `Category`, `Area_KM2`, and `Percentage` (with optional `ID`). Transition workbooks use `Transition_Period`, `Category_Y1`, `Category_Y2`, and `Area_KM2` (with optional `ID_Y1` and `ID_Y2`).
