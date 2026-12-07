# Melbourne PT Explorer

Interactive Shiny dashboard exploring public transport service availability across 35 Greater Melbourne Local Government Areas (LGAs).

## How to Run Locally

1. Open `Melbourne_PT_Dashboard.Rproj` in RStudio.
2. Run the app:
   ```r
   shiny::runApp("app.R")
   ```

*(Optional)* To rebuild the cleaned and processed datasets from `data_raw/`:
```r
source("scripts/01_preprocessing.R")
source("scripts/02_data_processing.R")
```

## Deploying (Posit Connect Cloud)

`manifest.json` is included at the root. If you update `app.R` or package dependencies, regenerate it before pushing:
```r
rsconnect::writeManifest()
```
