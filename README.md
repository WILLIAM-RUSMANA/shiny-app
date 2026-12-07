# Melbourne PT Explorer — CSE2DV Assessment 2 (Task 2)

**Author:** William Ekapanna Rusmana  
**Subject:** CSE2DV — Data Visualisation (Semester 2026)  
**Topic:** Public Transport Service Availability Across Greater Melbourne LGAs

---

## Project Structure

```
Shiny App/
├── app.R                            # 6-tab Shiny web application (Task 2B)
├── Melbourne_PT_Dashboard.Rproj     # RStudio project file
├── .rscignore                       # Keeps shinyapps.io bundle lightweight (~1.7 MB)
├── Task2A_Data_Processing.Rmd       # Documented Task 2A data processing (TA1–TA3)
├── Task2A_Data_Processing.html      # Knitted HTML report for Task 2A
├── scripts/
│   ├── 01_preprocessing.R           # Reproduces Task 1B cleaning & validation
│   ├── 02_data_processing.R         # Generates TA1, TA2, TA3 processed tables
│   └── render_task2a.R              # Knits Task2A_Data_Processing.Rmd -> HTML
├── data_raw/                        # All 9 provided files + ABS 2024 Table 3 XLSX
├── data_processed/                  # Cleaned (Task 1B) & processed (Task 2A) .rds/.csv files
├── task1_docs/                      # Original instructions & Task 1 files
└── Melbourne_PT_Dashboard.zip       # Submission-ready R project ZIP
```

---

## 1. Running the App Locally

1. Open `Melbourne_PT_Dashboard.Rproj` in RStudio.
2. (Optional) To regenerate all cleaned and processed data from `data_raw/`:
   ```r
   source("scripts/01_preprocessing.R")
   source("scripts/02_data_processing.R")
   ```
3. Launch the Shiny app:
   ```r
   shiny::runApp("app.R")
   ```

---

## 2. Publishing Online to shinyapps.io

`rsconnect` is installed and `.rscignore` is preconfigured so only `app.R` and `data_processed/` are uploaded.

1. Sign in to [https://www.shinyapps.io](https://www.shinyapps.io).
2. Go to **Account → Tokens → Show → Copy to clipboard** and run `rsconnect::setAccountInfo(...)` in RStudio Console.
3. Deploy from inside this project folder:
   ```r
   rsconnect::deployApp(appName = "melbourne-pt-explorer")
   ```

---

## 3. 10-Minute Zoom Cloud Recording Walkthrough Guide (Target: 9.5–10.5 min)

*Turn your camera ON and record to **Zoom Cloud** (submit both link and passcode).*

1. **0:00 – 0:45 | Self-Introduction & Problem Context** — Introduce yourself and open **Tab 1 (Public Presentation)** to explain the public-facing goal across 35 Greater Melbourne LGAs.
2. **0:45 – 2:00 | Purpose, Narrative & Task Abstractions (Tab 2)** — Show the 3-step progression: **Raw scale (TA1)** → **Processed rates/densities (TA2)** → **Normalised 0–100 composite index (TA3)**.
3. **2:00 – 3:30 | Raw Data & Preprocessing Decisions (Tabs 3 & 4)** — Walk through external ABS 2024 Table 3 + key fixes: comma repairs (S1/S2), Melbourne 2 km CBD fix (I1), Darebin outlier (I2), Unincorporated Vic exclusion (I3), Wyndham code recovery (M4), ASGS 2021→2024 mapping (L1), and partial boundaries (L4).
4. **3:30 – 4:30 | Processed Tables (Tab 5)** — Show the TA1, TA2, and TA3 tables and CSV export.
5. **4:30 – 8:30 | Live Demo of Tab 1 (Steps 1, 2, 3)** — Step 1 raw scale (Casey/Hume + stop map), Step 2 fair comparison (choropleth, CBD scatter, dumbbell rank reversal), Step 3 0–100 index (Darebin profile card, neighbour comparison, live weight sliders & sensitivity table).
6. **8:30 – 9:45 | Key Findings, Limitations & Improvements (Tab 1 Footer & Tab 6)** — Discuss LGA aggregation, daytime commuters vs. usual residents, Euclidean distance, route-wide frequency coverage, and future improvements (SA2 granularity, GTFS stop headways, walking isochrones).
