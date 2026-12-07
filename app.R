# ==============================================================================
# CSE2DV Assessment 2 — Task 2B: Interactive Public Presentation (Shiny App)
# Title:  Greater Melbourne Public Transport Service Availability Explorer
# Author: William Ekapanna Rusmana
# ==============================================================================

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(stringr)
library(readr)
library(ggplot2)
library(scales)
library(leaflet)
library(sf)
library(DT)
library(htmltools)

# ------------------------------------------------------------------------------
# 1. Load pre-processed datasets (from Task 1B & Task 2A)
# ------------------------------------------------------------------------------
DATA_DIR <- "data_processed"

clean_lga_base          <- readRDS(file.path(DATA_DIR, "clean_lga_base.rds"))
clean_adjacent          <- readRDS(file.path(DATA_DIR, "clean_adjacent.rds"))
lga_geo_wgs84           <- readRDS(file.path(DATA_DIR, "lga_geo_wgs84.rds"))
ta1_lga_scale           <- readRDS(file.path(DATA_DIR, "ta1_lga_scale.rds"))
ta1_stops_by_mode_long  <- readRDS(file.path(DATA_DIR, "ta1_stops_by_mode_long.rds"))
ta1_routes_by_mode_long <- readRDS(file.path(DATA_DIR, "ta1_routes_by_mode_long.rds"))
ta1_stops_map           <- readRDS(file.path(DATA_DIR, "ta1_stops_map.rds"))
ta2_lga_fair            <- readRDS(file.path(DATA_DIR, "ta2_lga_fair.rds"))
ta3_lga_index           <- readRDS(file.path(DATA_DIR, "ta3_lga_index.rds"))
ta3_sensitivity         <- readRDS(file.path(DATA_DIR, "ta3_sensitivity.rds"))
ta3_sensitivity_summary <- readRDS(file.path(DATA_DIR, "ta3_sensitivity_summary.rds"))
ta3_weight_scenarios    <- readRDS(file.path(DATA_DIR, "ta3_weight_scenarios.rds"))
issue_log               <- read_csv(file.path(DATA_DIR, "preprocessing_issue_log.csv"), show_col_types = FALSE)
checks_summary          <- read_csv(file.path(DATA_DIR, "preprocessing_checks_summary.csv"), show_col_types = FALSE)
prep_evidence           <- readRDS(file.path(DATA_DIR, "preprocessing_evidence.rds"))

# Comparable 35 LGA spatial layer joined with TA1/TA2/TA3 attributes
lga_geo_35 <- lga_geo_wgs84 %>%
  inner_join(ta3_lga_index %>% select(-lga_name21), by = "lga_code21")

# Choices & consistent accessible colour palettes
all_lga_names <- sort(ta1_lga_scale$lga_name21)
sector_levels <- c("Inner Melbourne", "Middle Melbourne", "Outer Melbourne")

PAL_STOP_MODE <- c(
  "Bus only"            = "#E69F00",
  "Tram only"           = "#009E73",
  "Train only"          = "#0072B2",
  "Shared (Bus + Tram)" = "#CC79A7"
)

PAL_ROUTE_MODE <- c(
  "Bus"   = "#E69F00",
  "Tram"  = "#009E73",
  "Train" = "#0072B2"
)

PAL_SECTOR <- c(
  "Inner"  = "#1B4F72",
  "Middle" = "#2E86C1",
  "Outer"  = "#7FB3D5"
)

PAL_COMPONENT <- c(
  "Density"      = "#1B4F72",
  "Per resident" = "#2E86C1",
  "Weekday"      = "#E67E22",
  "Modes"        = "#8E44AD"
)

# Helper: HTML progress bar for profile card (never wraps score onto 2 lines)
mini_bar_html <- function(label, val, col) {
  pct <- max(0, min(100, round(val, 1)))
  tags$div(
    class = "mb-2",
    tags$div(
      class = "d-flex justify-content-between align-items-baseline small",
      style = "gap: 10px;",
      tags$span(label, style = "min-width: 0;"),
      tags$strong(sprintf("%.1f / 100", val), style = "white-space: nowrap; flex-shrink: 0;")
    ),
    tags$div(
      class = "progress",
      style = "height: 8px; background-color: #e9ecef;",
      tags$div(
        class = "progress-bar",
        role = "progressbar",
        style = paste0("width:", pct, "%; background-color:", col, ";")
      )
    )
  )
}

# Helper: format nullable facility count safely
fmt_fac <- function(x, note = "Not available") {
  if (is.na(x)) note else format(x, big.mark = ",")
}

# ------------------------------------------------------------------------------
# 2. UI (6 Required Tabs following CSE2DV Assessment 2 Template)
# ------------------------------------------------------------------------------
ui <- page_navbar(
  title = tags$strong("Melbourne PT Explorer"),
  id = "main_nav",
  fillable = FALSE,
  fluid = TRUE,
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#1B365D",
    secondary = "#18BC9C",
    base_font = font_google("Inter")
  ),
  header = tags$head(
    tags$style(HTML("
      .navbar .container-fluid { max-width: 100%; padding-left: 1.25rem; padding-right: 1.25rem; }
      .navbar-nav .nav-link { white-space: nowrap; font-size: 0.92rem; padding-left: 0.75rem !important; padding-right: 0.75rem !important; }
      .selectize-input { padding-right: 30px !important; }
      .dataTables_length select { padding-right: 26px !important; min-width: 68px; }
      .hero-banner {
        background: linear-gradient(135deg, #1B365D 0%, #2C5282 100%);
        color: #ffffff;
        border-radius: 10px;
        padding: 1.1rem 1.4rem;
        margin-bottom: 1rem;
      }
      .hero-banner p { margin-bottom: 0; opacity: 0.93; font-size: 0.94rem; }
      .reading-tip {
        background: #FFF9E6;
        border-left: 4px solid #F39C12;
        padding: 0.7rem 0.85rem;
        border-radius: 6px;
        font-size: 0.84rem;
        color: #5D4037;
      }
      .caution-box {
        background: #FDEDEC;
        border-left: 4px solid #E74C3C;
        padding: 0.65rem 0.85rem;
        border-radius: 6px;
        font-size: 0.83rem;
        color: #78281F;
      }
      .info-pill {
        display: inline-block;
        padding: 0.2rem 0.55rem;
        border-radius: 999px;
        font-size: 0.76rem;
        font-weight: 600;
        background: #EBF5FB;
        color: #1B4F72;
        margin-right: 0.35rem;
        margin-bottom: 0.25rem;
      }
      .flag-pill {
        display: inline-block;
        padding: 0.2rem 0.55rem;
        border-radius: 999px;
        font-size: 0.76rem;
        font-weight: 600;
        background: #FDEBD0;
        color: #9C640C;
      }
      .profile-kpi-grid {
        display: grid;
        grid-template-columns: repeat(3, minmax(0, 1fr));
        gap: 0.55rem;
        margin-bottom: 0.6rem;
      }
      .profile-stat {
        background: #F8F9FA;
        border: 1px solid #E9ECEF;
        border-radius: 8px;
        padding: 0.55rem 0.5rem;
        text-align: center;
      }
      .profile-stat .val {
        font-size: 1.15rem;
        font-weight: 700;
        color: #1B365D;
        line-height: 1.25;
        white-space: nowrap;
      }
      .profile-stat .lbl {
        font-size: 0.73rem;
        color: #6C757D;
        white-space: nowrap;
      }
      .nav-pills { flex-wrap: nowrap; overflow-x: auto; gap: 0.45rem; }
      .nav-pills .nav-link { color: #1B365D; border: 1px solid #D5DBDB; background: #fff; white-space: nowrap; font-size: 0.9rem; }
      .nav-pills .nav-link.active { background-color: #1B365D; color: #fff; font-weight: 600; border-color: #1B365D; }
      .card { margin-bottom: 1rem; }
      .card-header { font-weight: 600; background-color: #F8FAFC; }
    "))
  ),

  # ============================================================================
  # TAB 1: PUBLIC PRESENTATION
  # ============================================================================
  nav_panel(
    "1. Public Presentation",
    div(
      class = "hero-banner",
      fluidRow(
        column(
          8,
          h4("Public Transport Service Availability Across Greater Melbourne LGAs", style = "margin-bottom:0.3rem; font-weight:700;"),
          p("Explore how bus, tram, and train services vary across 35 Greater Melbourne Local Government Areas (LGAs) in three progressive steps: raw scale (Step 1), fair population- and area-adjusted comparison (Step 2), and an interactive 0–100 composite service index (Step 3).")
        ),
        column(
          4,
          class = "d-flex align-items-center justify-content-md-end mt-2 mt-md-0",
          div(
            style = "text-align:right; font-size:0.85rem; opacity:0.95;",
            tags$div(tags$strong("35"), " Comparable LGAs (excl. Unincorp. Vic)"),
            tags$div(tags$strong("5.42M"), " Residents (ABS 2024) | ", tags$strong("21,383"), " Unique Stops"),
            tags$div(tags$strong("498"), " Unique Routes (453 with frequency data)")
          )
        )
      )
    ),

    navset_pill(
      id = "presentation_step",

      # ------------------------------------------------------------------------
      # STEP 1: SCALE (RAW VALUES)
      # ------------------------------------------------------------------------
      nav_panel(
        title = "Step 1: Scale (Raw Values)",
        value = "step1",
        div(class = "mt-3"),
        layout_sidebar(
          fillable = FALSE,
          sidebar = sidebar(
            width = 290,
            title = "Step 1 Controls",
            selectInput(
              "s1_highlight",
              "Highlight LGA (or click map/bar):",
              choices = c("None" = "None", all_lga_names),
              selected = "Casey"
            ),
            checkboxGroupInput(
              "s1_sectors",
              "Metropolitan sector:",
              choices = sector_levels,
              selected = sector_levels
            ),
            radioButtons(
              "s1_metric",
              "Raw count to display:",
              choices = c("Unique stops" = "stops", "Unique routes" = "routes"),
              selected = "stops"
            ),
            radioButtons(
              "s1_sort",
              "Sort order:",
              choices = c("Most to fewest" = "desc", "Fewest to most" = "asc"),
              selected = "desc"
            ),
            checkboxGroupInput(
              "s1_map_modes",
              "Map stop modes:",
              choices = c("Bus only", "Tram only", "Train only", "Shared (multi-mode)"),
              selected = c("Bus only", "Tram only", "Train only", "Shared (multi-mode)")
            ),
            div(
              class = "reading-tip",
              tags$strong("Reading tip: "),
              "Outer LGAs like Casey (1,286 stops) and Hume (1,027) top the raw stop list mainly because they cover huge land areas and large populations. Raw counts show ",
              tags$strong("scale"), ", not fairness — continue to ", tags$strong("Step 2"), " to adjust for population and land area."
            )
          ),
          layout_columns(
            col_widths = c(7, 5),
            card(
              card_header(textOutput("s1_bar_title")),
              plotOutput("s1_bar_plot", height = "650px", click = "s1_bar_click"),
              card_footer(
                class = "text-muted small",
                "Each physical stop is counted once (distinct stop_id) and assigned to an exclusive mode group so stacked segments sum exactly to total unique stops. Click any bar to highlight that LGA."
              )
            ),
            card(
              card_header("Where are the stops located? (Click any LGA to highlight)"),
              leafletOutput("s1_stop_map", height = "585px"),
              card_footer(
                class = "text-muted small",
                uiOutput("s1_map_caption")
              )
            )
          )
        )
      ),

      # ------------------------------------------------------------------------
      # STEP 2: FAIR COMPARISON (PROCESSED VALUES)
      # ------------------------------------------------------------------------
      nav_panel(
        title = "Step 2: Fair Comparison (Processed)",
        value = "step2",
        div(class = "mt-3"),
        layout_sidebar(
          fillable = FALSE,
          sidebar = sidebar(
            width = 295,
            title = "Step 2 Controls",
            selectInput(
              "s2_measure",
              "Choose fair measure:",
              choices = c(
                "Stops per km² (density)"      = "stops_per_sqkm",
                "Stops per 1,000 residents"    = "stops_per_1000",
                "Weekday freq / 1,000 res."    = "weekday_freq_per_1000"
              ),
              selected = "stops_per_sqkm"
            ),
            selectInput(
              "s2_highlight",
              "Highlight LGA (or click map):",
              choices = c("None" = "None", all_lga_names),
              selected = "Casey"
            ),
            radioButtons(
              "s2_dumbbell_scope",
              "Dumbbell chart LGAs:",
              choices = c("Top 15 by raw stops" = "top15", "All 35 LGAs" = "all35"),
              selected = "top15"
            ),
            uiOutput("s2_measure_note"),
            div(
              class = "reading-tip mt-2",
              tags$strong("How to read Step 2: "),
              "Compare the choropleth map (inner–outer pattern), the distance scatter plot, and the rank-shift dumbbell chart. Notice how outer growth LGAs drop sharply in rank once land area or population is accounted for."
            )
          ),
          layout_columns(
            col_widths = c(6, 6),
            card(
              card_header(textOutput("s2_map_title")),
              leafletOutput("s2_choropleth", height = "440px"),
              card_footer(class = "text-muted small", "5-class sequential quantile scale (darker = higher value). Click any LGA polygon to highlight it across all three panels.")
            ),
            card(
              card_header("Service Level vs. Straight-Line Distance from Melbourne CBD"),
              plotOutput("s2_scatter", height = "440px"),
              card_footer(class = "text-muted small", "Bubble size = ABS 2024 resident population; colour = dominant sector. Distance is straight-line (Euclidean) to State Library of Victoria, not travel time.")
            )
          ),
          card(
            card_header("What Does Fair Adjustment Change? Raw Stop Rank (open) vs. Fair Measure Rank (filled)"),
            plotOutput("s2_dumbbell", height = "440px"),
            card_footer(class = "text-muted small", "Rank 1 = highest. Teal lines show LGAs that move UP when adjusted fairly; coral lines show LGAs that move DOWN compared with raw stop count.")
          )
        )
      ),

      # ------------------------------------------------------------------------
      # STEP 3: OVERALL POSITION (NORMALISED / INDEXED VALUE)
      # ------------------------------------------------------------------------
      nav_panel(
        title = "Step 3: Overall Position (0–100 Index)",
        value = "step3",
        div(class = "mt-3"),
        layout_sidebar(
          fillable = FALSE,
          sidebar = sidebar(
            width = 300,
            title = "What matters most to you?",
            selectInput(
              "s3_preset",
              "Weighting preset (sensitivity):",
              choices = c(
                "Equal (25/25/25/25)"      = "S0",
                "Density (50/20/20/10)"    = "S1",
                "Per-resident (15/50/25/10)" = "S2",
                "Weekday freq (15/15/55/15)" = "S3",
                "Mode variety (15/15/20/50)" = "S4",
                "No mode weight (35/30/35/0)" = "S5"
              ),
              selected = "S0"
            ),
            sliderInput("w_density",  "Stop density (stops / km²):",        min = 0, max = 100, value = 25, step = 5),
            sliderInput("w_resident", "Stops per 1,000 residents:",         min = 0, max = 100, value = 25, step = 5),
            sliderInput("w_weekday",  "Weekday service per 1,000 res.:",    min = 0, max = 100, value = 25, step = 5),
            sliderInput("w_modes",    "Mode variety (Bus / Tram / Train):", min = 0, max = 100, value = 25, step = 5),
            uiOutput("s3_weight_norm_badge"),
            actionButton("s3_reset", "Reset to Equal (25% each)", class = "btn-sm btn-outline-primary w-100 mt-1 mb-2"),
            hr(class = "my-2"),
            selectInput(
              "s3_selected_lga",
              "Inspect LGA Profile (or click bar/row):",
              choices = all_lga_names,
              selected = "Darebin"
            ),
            div(
              class = "reading-tip mt-2",
              tags$strong("Important reminder: "),
              "Weights are a value judgement. Each component is min–max scaled (0–100) across the 35 LGAs. This index reflects ",
              tags$strong("relative position"), ", not personal accessibility or service quality."
            )
          ),
          layout_columns(
            col_widths = c(7, 5),
            card(
              card_header("Combined 0–100 Service Index Ranking (Split by Weighted Component)"),
              plotOutput("s3_index_bar", height = "680px", click = "s3_bar_click"),
              card_footer(class = "text-muted small", "Left dot indicates dominant metropolitan sector (Dark = Inner, Medium = Middle, Light = Outer). Click any bar to inspect its LGA profile.")
            ),
            card(
              card_header("Selected LGA Profile Card"),
              uiOutput("s3_profile_card")
            )
          ),
          card(
            card_header("Component Scores Table (0–100 Scale with Live Weighted Index — Click Any Row to Inspect)"),
            DTOutput("s3_scores_table")
          ),
          card(
            card_header("Weighting Sensitivity Test (6 Scenarios vs. Equal Weights)"),
            p(class = "small text-muted mb-2", "How much does the ranking depend on what the viewer values? Spearman rank correlation compares each alternative weighting against Equal Weights (25% each)."),
            DTOutput("s3_sens_table"),
            card_footer(
              class = "small text-muted",
              tags$strong("Takeaway: "),
              "Overall rankings are broadly robust (Spearman ρ = 0.897 to 0.983), with inner/middle multi-modal LGAs consistently at the top and outer fringe LGAs at the bottom — though individual mid-table LGAs can shift by up to 11 places depending on whether per-resident supply or stop density is prioritised."
            )
          )
        )
      )
    ),

    # Key Findings & Limitations Footer Card (visible across Tab 1)
    card(
      card_header("Key Findings & Interpretation Limitations"),
      layout_columns(
        col_widths = c(6, 6),
        div(
          h6("Key Findings Supported by the Data", class = "text-primary fw-bold"),
          tags$ul(
            class = "small mb-0",
            tags$li(tags$strong("Raw counts measure scale, not fairness (Step 1): "),
                    "Outer growth LGAs such as Casey (1,286 unique stops), Hume (1,027), Wyndham (934), and Whittlesea (915) have the most physical stops, yet rely mainly on buses and trains across very large geographic areas."),
            tags$li(tags$strong("Adjusting for land area and residents reverses the rankings (Step 2): "),
                    "Stop density declines sharply with distance from Melbourne CBD — inner and middle LGAs (Port Phillip 18.3, Stonnington 17.8, Glen Eira 17.1, Melbourne 16.2, Darebin 16.0 stops/km²) have far denser networks than outer LGAs (< 4 stops/km²). Casey drops from #1 in raw stops to #23 in stop density."),
            tags$li(tags$strong("Multi-modal inner/middle LGAs lead the composite index (Step 3): "),
                    "Under equal weights, Darebin (85.3), Stonnington (83.1), Maribyrnong (78.3), Whitehorse (78.2), and Yarra (76.6) rank highest because they combine high stop density, strong per-resident coverage, frequent weekday routes, and all 3 modes (Bus, Tram, Train)."),
            tags$li(tags$strong("Weighting choices matter most in the middle of the table: "),
                    "Across five alternative weightings, top and bottom groups remain consistent (ρ = 0.897–0.983), but individual LGAs can move up to 11 ranks — illustrating why any index reflects a judgement.")
          )
        ),
        div(
          h6("Data Limitations & Responsible Interpretation", class = "text-danger fw-bold"),
          tags$ul(
            class = "small mb-0",
            tags$li(tags$strong("LGA aggregation hides local pockets: "),
                    "LGA averages mask stark differences between well-served transit corridors and car-dependent suburbs inside the same municipality."),
            tags$li(tags$strong("Residents vs. daytime users: "),
                    "ABS 2024 figures measure usual residents, not commuters, students, or visitors — this notably affects City of Melbourne's per-resident rates."),
            tags$li(tags$strong("Straight-line distance & route-wide frequency: "),
                    "CBD distance is Euclidean (straight line to State Library of Victoria), not actual travel time. Route frequencies are route-wide estimates; 45 of 498 routes lack frequency data (kept as NA, never 0) and 4 outer partial-boundary LGAs have 50–58% coverage (explicitly flagged)."),
            tags$li(tags$strong("Boundary & scope decisions: "),
                    "Unincorporated Vic (0.18 km², 964 residents, 2 stop records) is excluded from rankings. Sector shares are used strictly as context and never used to split LGA indicators. Facility counts and age distributions are descriptive context only, not causal explanations.")
          )
        )
      )
    )
  ),

  # ============================================================================
  # TAB 2: PURPOSE AND DESIGN
  # ============================================================================
  nav_panel(
    "2. Purpose & Design",
    card(
      card_header("Presentation Purpose, Target Audience & Narrative Structure"),
      layout_columns(
        col_widths = c(4, 4, 4),
        div(
          h6("Purpose", class = "text-primary fw-bold"),
          p(class = "small mb-0", "Help members of the public compare public transport service availability across Greater Melbourne Local Government Areas (LGAs), understand how geography and population shape service access, and recognise what area-level transport statistics can — and cannot — tell us.")
        ),
        div(
          h6("Target Audience", class = "text-primary fw-bold"),
          p(class = "small mb-0", "Residents, commuters, and local community groups with no assumed technical background in data analysis, public transport GTFS feeds, or ABS geographic boundaries. Explanations use plain language, transparent labels, and explicit caution boxes.")
        ),
        div(
          h6("3-Step Narrative Structure", class = "text-primary fw-bold"),
          tags$ol(
            class = "small mb-0",
            tags$li(tags$strong("Step 1 — Scale (Raw): "), "Start with raw stop & route counts so viewers see why big outer LGAs appear large on paper."),
            tags$li(tags$strong("Step 2 — Fair Comparison (Processed): "), "Adjust for population and land area to reveal the inner-to-outer density gradient and rank shifts."),
            tags$li(tags$strong("Step 3 — Overall Position (Normalised): "), "Combine four indicators into an adjustable 0–100 index so viewers explore trade-offs and sensitivity.")
          )
        )
      )
    ),

    card(
      card_header("Task Abstractions (Action–Target Framework from Task 1A)"),
      p(class = "small text-muted", "Each task abstraction demonstrates a distinct form of data use (Raw value, Processed value, Normalised/Indexed value) working together to tell a coherent public story."),
      DTOutput("task_abstraction_table")
    ),

    card(
      card_header("Selected Visual Idioms, Rationale & Alignment with Task 1A"),
      p(class = "small text-muted", "All planned idioms from the Task 1A Presentation Plan are implemented directly in Tab 1. One methodological refinement carried forward from Task 1B (Issue L4) is using stops inside the supplied LGA polygon (stops_in_boundary / sqkm) as the primary stop-density numerator so the four partial-boundary outer LGAs (Macedon Ranges, Mitchell, Moorabool, Murrindindi) divide counts and areas over matching geography."),
      DTOutput("idiom_table")
    )
  ),

  # ============================================================================
  # TAB 3: RAW DATA
  # ============================================================================
  nav_panel(
    "3. Raw Data",
    card(
      card_header("Raw Dataset Inventory & Sources"),
      p(class = "small text-muted", "Ten datasets were inspected and integrated: nine provided as part of the CSE2DV assessment package and one external population dataset downloaded directly from the Australian Bureau of Statistics (ABS)."),
      DTOutput("raw_data_table")
    ),

    card(
      card_header("Dataset Roles, Scope & Linkage Architecture"),
      layout_columns(
        col_widths = c(6, 6),
        div(
          h6("Geographic Scope & ASGS Version Alignment", class = "text-primary fw-bold"),
          tags$ul(
            class = "small mb-0",
            tags$li(tags$strong("Provided PTV & boundary datasets (ASGS 2021): "),
                    "Cover 36 selected Greater Melbourne polygons (35 comparable LGAs plus Unincorporated Vic). However, lga_stops_routes.csv originally contains 41,188 records across all 80 Victorian LGAs and must be filtered to scope."),
            tags$li(tags$strong("External ABS 2024 Population Data (ASGS 2024): "),
                    "Downloaded from ABS Regional Population by Age and Sex, 2024 (Table 3: Persons by LGA, 30 June 2024; file 32350DS0003_2024.xlsx). Covers all 547 Australian LGAs (27,194,369 residents), filtered to Victoria (80 LGAs) and linked to 2021 codes via LGA_2021_LGA_2024.csv so Moreland (25250) correctly maps to Merri-bek (24700)."),
            tags$li(tags$strong("Context-only tables: "),
                    "lga_sector.csv (metropolitan sector overlap), lga_adjacents.csv (neighbour pairs), and lga_details.csv (education, higher education, health, and public facilities) provide supporting context only and never split or distort transport indicators.")
          )
        ),
        div(
          h6("Unit-of-Analysis Safeguards", class = "text-primary fw-bold"),
          tags$ul(
            class = "small mb-0",
            tags$li(tags$strong("Stop-route records vs. unique stops: "),
                    "One physical stop often serves multiple routes; raw row counts double-count stops. Unique stops are counted strictly as distinct stop_id."),
            tags$li(tags$strong("Composite route keys: "),
                    "Route names alone are ambiguous across 89 frequency rows and 595 in-scope stop-route records have blank route numbers. Routes are linked using the composite key vehicle | route_number | route_name."),
            tags$li(tags$strong("Missing values never coerced to zero: "),
                    "Unmatched route frequencies (45 of 498 routes) and missing facility counts (Melbourne; Darebin outlier) remain NA and are clearly disclosed alongside coverage percentages.")
          )
        )
      )
    )
  ),

  # ============================================================================
  # TAB 4: PREPROCESSING ISSUES
  # ============================================================================
  nav_panel(
    "4. Preprocessing",
    card(
      card_header("Complete Issue Log & Cleaning Decisions (From Task 1B)"),
      p(class = "small text-muted", "Every CSV file was inspected line-by-line as text before numeric conversion. Fifteen issues across Structure (S1–S3), Illogical values (I1–I3), Missing values (M1–M4), and Linkage (L1–L5) were detected, verified against independent sources, and handled transparently."),
      DTOutput("preprocessing_table")
    ),

    card(
      card_header("Verification Evidence & Recommended Checks"),
      navset_tab(
        nav_panel(
          "9 Recommended Checks",
          div(class = "mt-3"),
          DTOutput("ev_checks_table")
        ),
        nav_panel(
          "Structure Repairs (S1–S2)",
          div(class = "mt-3"),
          p(class = "small text-muted", "Two CSV files contained unquoted thousands commas inside numeric fields, shifting columns silently under naive read_csv(). Targeted line repairs were validated against lga_area.geojson and lga_area.csv."),
          DTOutput("ev_structure_table"),
          div(class = "mt-3"),
          DTOutput("ev_repair_table")
        ),
        nav_panel(
          "Population Reconciliation (L1–L2)",
          div(class = "mt-3"),
          p(class = "small text-muted", "ABS Table 3 LGA rows sum identically to the published Australia total (27,194,369). Using LGA_2021_LGA_2024.csv resolved the Moreland (25250) -> Merri-bek (24700) code change with 0 unmatched LGAs."),
          DTOutput("ev_pop_table")
        ),
        nav_panel(
          "Route Frequency Linkage (M3)",
          div(class = "mt-3"),
          p(class = "small text-muted", "All 453 frequency rows matched an in-scope route; 45 of 498 in-scope routes had no frequency record and were kept as NA rather than zero."),
          DTOutput("ev_freq_table")
        ),
        nav_panel(
          "Partial Boundaries (L4)",
          div(class = "mt-3"),
          p(class = "small text-muted", "Point-in-polygon checks in EPSG:7899 revealed that 4 outer LGAs (plus Unincorporated Vic) have supplied polygons covering only part of the full LGA. Using stops_in_boundary / sqkm ensures stop density divides matching geographies."),
          DTOutput("ev_boundary_table")
        )
      )
    )
  ),

  # ============================================================================
  # TAB 5: PROCESSED DATA
  # ============================================================================
  nav_panel(
    "5. Processed Data",
    card(
      card_header("Processed Data Catalogue (Task 2A Outputs)"),
      p(class = "small text-muted", "All cleaned datasets from Task 1B were transformed via scripts/02_data_processing.R (documented in Task2A_Data_Processing.Rmd / .html) into presentation-ready tables stored in data_processed/."),
      DTOutput("processed_table_list")
    ),

    card(
      card_header(
        div(
          class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
          tags$span("Interactive Processed Table Explorer"),
          div(
            class = "d-flex align-items-center gap-2",
            selectInput(
              "t5_table_choice",
              label = NULL,
              choices = c(
                "TA1: Scale — Raw Counts (35 LGAs)"                = "ta1",
                "TA2: Fair Comparison — Rates & Ranks (35 LGAs)"   = "ta2",
                "TA3: Overall Position — 0-100 Index (35 LGAs)"    = "ta3",
                "TA3: Weighting Sensitivity by LGA (35 LGAs)"      = "sens",
                "Clean Base LGA Table (36 LGAs incl. Unincorp.)"   = "base"
              ),
              selected = "ta3",
              width = "340px"
            ),
            downloadButton("t5_download_csv", "Download CSV", class = "btn-sm btn-primary")
          )
        )
      ),
      uiOutput("t5_table_desc"),
      DTOutput("main_processed_table")
    )
  ),

  # ============================================================================
  # TAB 6: STUDENT CREDIT
  # ============================================================================
  nav_panel(
    "6. Student Credit",
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Student Information"),
        tags$p(tags$strong("Student name: "), "William Ekapanna Rusmana"),
        tags$p(tags$strong("Subject code: "), "CSE2DV — Data Visualisation (Semester 2026)"),
        tags$p(tags$strong("Assessment: "), "Assessment 2 — Interactive Commute Pattern Dashboard (Task 2)"),
        tags$p(class = "mb-0", tags$strong("Application title: "), "Greater Melbourne Public Transport Service Availability Explorer")
      ),
      card(
        card_header("Individual Work Statement"),
        p(class = "mb-0", "This application and its accompanying data preprocessing and processing pipelines were prepared by William Ekapanna Rusmana as an individual submission for CSE2DV Assessment 2. All analytical decisions, task abstractions, data quality treatments, visualisations, and interpretations align directly with the student's Task 1A Presentation Plan and Task 1B Data Preprocessing report.")
      )
    ),

    card(
      card_header("Data Acknowledgements"),
      tags$ul(
        class = "small mb-0",
        tags$li(tags$strong("Public Transport Victoria (PTV) / Department of Transport and Planning (Victoria): "),
                "Public transport stop locations (stops.geojson), stop-route records (lga_stops_routes.csv), and route-level service frequency estimates (routes_city_freq.csv), provided via the CSE2DV assessment package."),
        tags$li(tags$strong("Australian Bureau of Statistics (ABS): "),
                "Regional population by age and sex, 2024 — Table 3: Estimated resident population by age, Local Government Areas, persons — 30 June 2024 (32350DS0003_2024.xlsx, released 28 August 2025), and ASGS 2021–2024 LGA correspondence (LGA_2021_LGA_2024.csv)."),
        tags$li(tags$strong("CSE2DV Teaching Team (La Trobe University): "),
                "LGA boundary geometry (lga_area.geojson), area and CBD distance context (lga_area.csv), metropolitan sector overlaps (lga_sector.csv), neighbour adjacencies (lga_adjacents.csv), facility context counts (lga_details.csv), and the base Shiny app six-tab template structure.")
      )
    ),

    card(
      card_header("AI Use Declaration"),
      p(class = "small mb-0", "AI coding assistance was used to support R Shiny UI layout structuring, interactive visualisation debugging, and code refactoring while strictly implementing the student's own Task 1A design plan, Task 1B preprocessing decisions, and verified indicator formulas. All data checks, processed tables, visual outputs, and written interpretations were reviewed and verified by the student.")
    )
  )
)

# ------------------------------------------------------------------------------
# 3. Server
# ------------------------------------------------------------------------------
server <- function(input, output, session) {

  # ============================================================================
  # TAB 1 — STEP 1: SCALE (RAW VALUES)
  # ============================================================================
  s1_filtered_lgas <- reactive({
    req(input$s1_sectors)
    ta1_lga_scale %>% filter(as.character(dominant_sector) %in% input$s1_sectors)
  })

  output$s1_bar_title <- renderText({
    if (input$s1_metric == "stops") {
      "Unique Stops by LGA (Stacked by Exclusive Stop Mode)"
    } else {
      "Unique Routes by LGA (Stacked by Transport Mode)"
    }
  })

  s1_ordered_names <- reactive({
    df <- s1_filtered_lgas()
    if (nrow(df) == 0) return(character(0))
    val_col <- if (input$s1_metric == "stops") df$unique_stops else df$unique_routes
    ord <- if (input$s1_sort == "desc") order(val_col, decreasing = FALSE) else order(val_col, decreasing = TRUE)
    df$lga_name21[ord]
  })

  output$s1_bar_plot <- renderPlot({
    df_lgas <- s1_filtered_lgas()
    validate(need(nrow(df_lgas) > 0, "Please select at least one metropolitan sector."))

    lvl <- s1_ordered_names()
    hl  <- input$s1_highlight

    if (input$s1_metric == "stops") {
      long_df <- ta1_stops_by_mode_long %>%
        filter(lga_name21 %in% df_lgas$lga_name21) %>%
        mutate(
          lga_name21 = factor(lga_name21, levels = lvl),
          is_hl = (as.character(lga_name21) == hl)
        )
      tot_df <- df_lgas %>%
        transmute(
          lga_name21 = factor(lga_name21, levels = lvl),
          total = unique_stops,
          is_hl = (as.character(lga_name21) == hl)
        )
      pal <- PAL_STOP_MODE
      xlab_txt <- "Unique physical stops (distinct stop_id)"
    } else {
      long_df <- ta1_routes_by_mode_long %>%
        filter(lga_name21 %in% df_lgas$lga_name21) %>%
        mutate(
          lga_name21 = factor(lga_name21, levels = lvl),
          is_hl = (as.character(lga_name21) == hl)
        )
      tot_df <- df_lgas %>%
        transmute(
          lga_name21 = factor(lga_name21, levels = lvl),
          total = unique_routes,
          is_hl = (as.character(lga_name21) == hl)
        )
      pal <- PAL_ROUTE_MODE
      xlab_txt <- "Unique routes (distinct vehicle | route_number | route_name)"
    }

    max_x <- max(tot_df$total, na.rm = TRUE)

    p <- ggplot(long_df, aes(x = count, y = lga_name21, fill = mode_group)) +
      geom_col(aes(alpha = if_else(hl == "None" | is_hl, 1, 0.55)), width = 0.72) +
      scale_alpha_identity() +
      scale_fill_manual(values = pal, name = NULL) +
      guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
      geom_text(
        data = tot_df,
        aes(x = total + max_x * 0.015, y = lga_name21, label = comma(total),
            fontface = if_else(is_hl, "bold", "plain")),
        inherit.aes = FALSE,
        hjust = 0, size = 3.2, color = "#2C3E50"
      ) +
      scale_x_continuous(limits = c(0, max_x * 1.14), labels = comma, expand = c(0, 0)) +
      labs(x = xlab_txt, y = NULL) +
      theme_minimal(base_size = 11) +
      theme(
        legend.position = "top",
        legend.justification = "left",
        legend.text = element_text(size = 9.5),
        legend.margin = margin(0, 0, 4, 0),
        plot.margin = margin(8, 16, 8, 8),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.y = element_text(
          size = 9.3,
          face = if_else(lvl == hl, "bold", "plain"),
          color = if_else(lvl == hl, "#1B365D", "#34495E")
        )
      )

    if (hl != "None" && hl %in% df_lgas$lga_name21) {
      hl_row <- tot_df %>% filter(as.character(lga_name21) == hl)
      p <- p + geom_col(
        data = hl_row,
        aes(x = total, y = lga_name21),
        inherit.aes = FALSE,
        fill = NA, color = "#1B365D", linewidth = 0.9, width = 0.72
      )
    }

    p
  })

  observeEvent(input$s1_bar_click, {
    lvl <- s1_ordered_names()
    if (length(lvl) == 0 || is.null(input$s1_bar_click$y)) return()
    idx <- round(input$s1_bar_click$y)
    if (idx >= 1 && idx <= length(lvl)) {
      updateSelectInput(session, "s1_highlight", selected = lvl[idx])
    }
  })

  # Step 1 Leaflet Stop Map (Esri.WorldGrayCanvas — clean, no API key watermark, direct render)
  output$s1_stop_map <- renderLeaflet({
    req(input$s1_sectors)

    geo_sub <- lga_geo_35 %>% filter(as.character(dominant_sector) %in% input$s1_sectors)
    hl      <- input$s1_highlight

    pts_sub <- ta1_stops_map %>%
      filter(
        as.character(dominant_sector) %in% input$s1_sectors,
        as.character(stop_mode) %in% input$s1_map_modes
      )

    if (hl != "None" && hl %in% geo_sub$lga_name21) {
      pts_hl    <- pts_sub %>% filter(lga_name21 == hl)
      pts_other <- pts_sub %>% filter(lga_name21 != hl)
      if (nrow(pts_other) > 2500) {
        set.seed(42)
        pts_other <- pts_other %>% slice_sample(n = 2500)
      }
      pts_show <- bind_rows(
        pts_other %>% mutate(is_hl = FALSE),
        pts_hl    %>% mutate(is_hl = TRUE)
      )
    } else {
      if (nrow(pts_sub) > 4500) {
        set.seed(42)
        pts_show <- pts_sub %>% slice_sample(n = 4500) %>% mutate(is_hl = TRUE)
      } else {
        pts_show <- pts_sub %>% mutate(is_hl = TRUE)
      }
    }

    mode_pal <- colorFactor(
      palette = c("#E69F00", "#009E73", "#0072B2", "#CC79A7"),
      levels  = c("Bus only", "Tram only", "Train only", "Shared (multi-mode)")
    )

    poly_labels <- lapply(seq_len(nrow(geo_sub)), function(i) {
      r <- geo_sub[i, ]
      HTML(sprintf(
        "<strong>%s</strong> (%s)<br>Unique stops: <strong>%s</strong><br>Unique routes: <strong>%s</strong><br>Modes: %s",
        r$lga_name21, r$dominant_sector, comma(r$unique_stops), comma(r$unique_routes), r$modes_present
      ))
    })

    m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) %>%
      addProviderTiles(providers$Esri.WorldGrayCanvas)

    if (nrow(geo_sub) > 0) {
      m <- m %>%
        addPolygons(
          data = geo_sub,
          layerId = ~lga_name21,
          fillColor = ~if_else(lga_name21 == hl, "#D6EAF8", "#FFFFFF"),
          fillOpacity = ~if_else(lga_name21 == hl, 0.45, 0.18),
          color = ~if_else(lga_name21 == hl, "#1B365D", "#7F8C8D"),
          weight = ~if_else(lga_name21 == hl, 2.8, 1.0),
          label = poly_labels,
          highlightOptions = highlightOptions(weight = 2.5, color = "#1B365D", bringToFront = FALSE)
        )
    }

    if (nrow(pts_show) > 0) {
      m <- m %>%
        addCircleMarkers(
          data = pts_show,
          lng = ~lon, lat = ~lat,
          radius = ~if_else(is_hl, 3.2, 2.0),
          stroke = FALSE,
          fillColor = ~mode_pal(as.character(stop_mode)),
          fillOpacity = ~if_else(is_hl, 0.88, 0.25),
          popup = ~sprintf(
            "<strong>%s</strong><br>LGA: %s<br>Mode: %s<br>Routes serving stop: %d",
            stop_name, lga_name21, stop_mode_label, n_routes
          )
        ) %>%
        addLegend(
          position = "bottomright",
          colors = c("#E69F00", "#009E73", "#0072B2", "#CC79A7"),
          labels = c("Bus only", "Tram only", "Train only", "Shared (Bus+Tram)"),
          title = "Stop mode",
          opacity = 0.92
        )
    }

    if (hl != "None" && hl %in% geo_sub$lga_name21) {
      bb <- st_bbox(geo_sub %>% filter(lga_name21 == hl))
      m <- m %>% fitBounds(as.numeric(bb["xmin"]), as.numeric(bb["ymin"]),
                           as.numeric(bb["xmax"]), as.numeric(bb["ymax"]),
                           options = list(padding = c(25, 25), maxZoom = 12))
    } else {
      m <- m %>% setView(lng = 145.05, lat = -37.85, zoom = 9)
    }

    m
  })

  observeEvent(input$s1_stop_map_shape_click, {
    clicked <- input$s1_stop_map_shape_click$id
    if (!is.null(clicked) && clicked %in% all_lga_names) {
      updateSelectInput(session, "s1_highlight", selected = clicked)
    }
  })

  output$s1_map_caption <- renderUI({
    hl <- input$s1_highlight
    if (hl != "None" && hl %in% ta1_lga_scale$lga_name21) {
      r <- ta1_lga_scale %>% filter(lga_name21 == hl)
      HTML(sprintf(
        "Showing all <strong>%s</strong> filtered stops inside <strong>%s</strong> (%s routes; %s) with surrounding LGAs dimmed for context.",
        comma(r$unique_stops), r$lga_name21, comma(r$unique_routes), r$modes_present
      ))
    } else {
      HTML("Showing stop locations across selected sectors (sampled to 4,500 points for smooth overview; select or click any LGA to display 100% of its stops).")
    }
  })

  # ============================================================================
  # TAB 1 — STEP 2: FAIR COMPARISON (PROCESSED VALUES)
  # ============================================================================
  s2_meta <- reactive({
    switch(
      input$s2_measure,
      "stops_per_sqkm" = list(
        col      = "stops_per_sqkm",
        rank_col = "rank_stops_per_sqkm",
        label    = "Stops per km² (in-boundary)",
        short    = "Stops / km²",
        note     = "Uses stops inside the supplied LGA polygon (stops_in_boundary ÷ sqkm) so the 4 outer LGAs with partial boundaries use matching geography."
      ),
      "stops_per_1000" = list(
        col      = "stops_per_1000",
        rank_col = "rank_stops_per_1000",
        label    = "Stops per 1,000 residents (ABS 2024)",
        short    = "Stops / 1k res.",
        note     = "Adjusts raw stop counts by ABS 2024 usual residents (via 2021->2024 LGA mapping). Note: excludes daytime commuters and visitors (important for City of Melbourne)."
      ),
      "weekday_freq_per_1000" = list(
        col      = "weekday_freq_per_1000",
        rank_col = "rank_weekday_per_1000",
        label    = "Weekday service frequency per 1,000 residents",
        short    = "Weekday / 1k",
        note     = "Sums weekday frequencies of matched routes per LGA divided by residents × 1,000. Missing route frequencies stay NA (never 0). Four outer LGAs have 50–58% route frequency coverage (flagged in tooltips)."
      )
    )
  })

  output$s2_measure_note <- renderUI({
    m <- s2_meta()
    div(class = "caution-box", tags$strong("Indicator note: "), m$note)
  })

  output$s2_map_title <- renderText({
    paste("Spatial Pattern:", s2_meta()$label)
  })

  # Direct renderLeaflet avoids hidden-tab proxy timing issues completely!
  output$s2_choropleth <- renderLeaflet({
    m    <- s2_meta()
    vals <- lga_geo_35[[m$col]]
    rnks <- lga_geo_35[[m$rank_col]]
    hl   <- input$s2_highlight

    pal <- colorQuantile("YlGnBu", domain = vals, n = 5)

    tips <- lapply(seq_len(nrow(lga_geo_35)), function(i) {
      r <- lga_geo_35[i, ]
      flag_txt <- if (r$data_flags != "None") sprintf("<br><span style='color:#B9770E;'>Flag: %s</span>", r$data_flags) else ""
      HTML(sprintf(
        "<strong>%s</strong> (%s)<br>%s: <strong>%.2f</strong><br>Fair rank: <strong>#%d</strong> (Raw stop rank: #%d)<br>Residents (2024): %s | CBD dist: %g km<br>Route freq coverage: %.1f%%%s",
        r$lga_name21, r$sector_mix, m$short, vals[i], rnks[i], r$rank_raw_stops,
        comma(r$population_2024), r$cbd_km, r$freq_coverage_pct, flag_txt
      ))
    })

    leaflet(data = lga_geo_35) %>%
      addProviderTiles(providers$Esri.WorldGrayCanvas) %>%
      setView(lng = 145.05, lat = -37.88, zoom = 9) %>%
      addPolygons(
        layerId = ~lga_name21,
        fillColor = ~pal(vals),
        fillOpacity = 0.82,
        color = ~if_else(lga_name21 == hl, "#E74C3C", "#FFFFFF"),
        weight = ~if_else(lga_name21 == hl, 3.2, 1.2),
        label = tips,
        highlightOptions = highlightOptions(weight = 2.8, color = "#1B365D", fillOpacity = 0.92, bringToFront = TRUE)
      ) %>%
      addLegend(
        position = "bottomright",
        pal = pal,
        values = vals,
        title = m$short,
        labFormat = function(type, cuts, p) {
          n <- length(cuts)
          sprintf("%.1f – %.1f", cuts[-n], cuts[-1])
        },
        opacity = 0.90
      )
  })

  observeEvent(input$s2_choropleth_shape_click, {
    clicked <- input$s2_choropleth_shape_click$id
    if (!is.null(clicked) && clicked %in% all_lga_names) {
      updateSelectInput(session, "s2_highlight", selected = clicked)
    }
  })

  # Step 2 Scatter / Bubble Plot (expanded margins & clean legends — zero clipping)
  output$s2_scatter <- renderPlot({
    m  <- s2_meta()
    hl <- input$s2_highlight

    df <- ta2_lga_fair %>%
      mutate(
        y_val = .data[[m$col]],
        sector_short = factor(str_remove(as.character(dominant_sector), " Melbourne"), levels = c("Inner", "Middle", "Outer")),
        is_hl = (lga_name21 == hl)
      )

    label_set <- unique(c(
      hl,
      df$lga_name21[which.max(df$y_val)],
      df$lga_name21[which.min(df$y_val)],
      "Melbourne", "Casey", "Darebin"
    ))
    lab_df <- df %>% filter(lga_name21 %in% label_set)

    ggplot(df, aes(x = cbd_km, y = y_val)) +
      geom_smooth(method = "loess", se = TRUE, color = "#7F8C8D", fill = "#D5DBDB",
                  linetype = "dashed", linewidth = 0.8, alpha = 0.35) +
      geom_point(
        aes(size = population_2024, fill = sector_short),
        shape = 21, color = "#FFFFFF", stroke = 0.9, alpha = 0.88
      ) +
      geom_point(
        data = df %>% filter(is_hl),
        aes(size = population_2024),
        shape = 21, fill = NA, color = "#E74C3C", stroke = 2.0
      ) +
      geom_text(
        data = lab_df,
        aes(
          label = lga_name21,
          fontface = if_else(is_hl, "bold", "plain"),
          hjust = case_when(cbd_km < 6 ~ 0, cbd_km > 48 ~ 1, TRUE ~ 0.5)
        ),
        vjust = -1.15, size = 3.1, color = "#1B365D", check_overlap = TRUE
      ) +
      scale_fill_manual(values = PAL_SECTOR, name = "Sector") +
      scale_size_continuous(
        range = c(3, 11),
        breaks = c(100000, 250000, 400000),
        labels = c("100k", "250k", "400k"),
        name = "Pop."
      ) +
      scale_x_continuous(expand = expansion(mult = c(0.08, 0.08))) +
      scale_y_continuous(expand = expansion(mult = c(0.08, 0.16))) +
      guides(
        fill = guide_legend(nrow = 1, override.aes = list(size = 4.2)),
        size = guide_legend(nrow = 1)
      ) +
      labs(
        x = "Straight-line distance to Melbourne CBD (km)",
        y = m$label
      ) +
      theme_minimal(base_size = 11) +
      theme(
        legend.position = "bottom",
        legend.box = "vertical",
        legend.margin = margin(0, 0, 0, 0),
        legend.spacing.y = unit(2, "pt"),
        plot.margin = margin(10, 16, 6, 10),
        panel.grid.minor = element_blank()
      )
  })

  # Step 2 Dumbbell Chart: Raw stop rank vs Fair measure rank
  output$s2_dumbbell <- renderPlot({
    m  <- s2_meta()
    hl <- input$s2_highlight

    df <- ta2_lga_fair %>%
      mutate(
        fair_rank = .data[[m$rank_col]],
        shift     = rank_raw_stops - fair_rank,
        direction = case_when(
          shift > 0  ~ "Improved",
          shift < 0  ~ "Dropped",
          TRUE       ~ "Unchanged"
        ),
        is_hl = (lga_name21 == hl)
      )

    if (input$s2_dumbbell_scope == "top15") {
      keep_names <- unique(c(
        (ta2_lga_fair %>% arrange(rank_raw_stops) %>% slice(1:15) %>% pull(lga_name21)),
        if (hl != "None") hl else character(0)
      ))
      df <- df %>% filter(lga_name21 %in% keep_names)
    }

    df <- df %>% arrange(desc(rank_raw_stops))
    lvl <- df$lga_name21
    df$lga_name21 <- factor(df$lga_name21, levels = lvl)

    ggplot(df, aes(y = lga_name21)) +
      geom_segment(
        aes(x = rank_raw_stops, xend = fair_rank, yend = lga_name21, color = direction),
        linewidth = 1.2, alpha = 0.85
      ) +
      geom_point(aes(x = rank_raw_stops, shape = "Raw rank"), size = 3.5, fill = "#FFFFFF", color = "#2C3E50", stroke = 1.2) +
      geom_point(aes(x = fair_rank, shape = "Fair rank", color = direction), size = 3.7) +
      scale_color_manual(
        values = c("Improved" = "#18BC9C", "Dropped" = "#E74C3C", "Unchanged" = "#7F8C8D"),
        name = "Rank shift:"
      ) +
      scale_shape_manual(
        values = c("Raw rank" = 21, "Fair rank" = 19),
        name = "Dot:"
      ) +
      guides(color = guide_legend(nrow = 1), shape = guide_legend(nrow = 1)) +
      scale_x_continuous(breaks = c(1, 5, 10, 15, 20, 25, 30, 35), limits = c(0.5, 36)) +
      labs(
        x = "Rank across 35 LGAs (1 = highest / most, 35 = lowest / fewest)",
        y = NULL
      ) +
      theme_minimal(base_size = 11) +
      theme(
        legend.position = "top",
        legend.justification = "left",
        legend.box = "horizontal",
        plot.margin = margin(8, 16, 8, 8),
        panel.grid.major.y = element_line(color = "#F0F3F4"),
        panel.grid.minor = element_blank(),
        axis.text.y = element_text(
          size = if (input$s2_dumbbell_scope == "all35") 8.5 else 10,
          face = if_else(lvl == hl, "bold", "plain"),
          color = if_else(lvl == hl, "#E74C3C", "#2C3E50")
        )
      )
  })

  # ============================================================================
  # TAB 1 — STEP 3: OVERALL POSITION (0–100 INDEX)
  # ============================================================================
  observeEvent(input$s3_preset, {
    ws <- ta3_weight_scenarios %>% filter(scenario_id == input$s3_preset)
    if (nrow(ws) == 1) {
      updateSliderInput(session, "w_density",  value = round(ws$w_density * 100))
      updateSliderInput(session, "w_resident", value = round(ws$w_resident * 100))
      updateSliderInput(session, "w_weekday",  value = round(ws$w_weekday * 100))
      updateSliderInput(session, "w_modes",    value = round(ws$w_modes * 100))
    }
  }, ignoreInit = TRUE)

  observeEvent(input$s3_reset, {
    updateSelectInput(session, "s3_preset", selected = "S0")
    updateSliderInput(session, "w_density",  value = 25)
    updateSliderInput(session, "w_resident", value = 25)
    updateSliderInput(session, "w_weekday",  value = 25)
    updateSliderInput(session, "w_modes",    value = 25)
  })

  s3_weights <- reactive({
    raw <- c(
      density  = input$w_density,
      resident = input$w_resident,
      weekday  = input$w_weekday,
      modes    = input$w_modes
    )
    tot <- sum(raw)
    if (tot <= 0) {
      c(density = 0.25, resident = 0.25, weekday = 0.25, modes = 0.25)
    } else {
      raw / tot
    }
  })

  output$s3_weight_norm_badge <- renderUI({
    w <- s3_weights()
    tags$div(
      class = "small text-muted mb-1",
      tags$strong("Effective weights (100%): "),
      sprintf("Density %.0f%% | Resident %.0f%% | Weekday %.0f%% | Modes %.0f%%",
              w["density"] * 100, w["resident"] * 100, w["weekday"] * 100, w["modes"] * 100)
    )
  })

  s3_live_index <- reactive({
    w <- s3_weights()

    df <- ta3_lga_index %>%
      mutate(
        pts_density  = w["density"]  * score_density,
        pts_resident = w["resident"] * score_per_resident,
        pts_weekday  = w["weekday"]  * score_weekday,
        pts_modes    = w["modes"]    * score_modes,
        live_index   = pts_density + pts_resident + pts_weekday + pts_modes,
        live_rank    = rank(-live_index, ties.method = "min"),
        live_pct     = round(100 * (n() - live_rank) / (n() - 1), 1),
        live_tier    = case_when(
          live_rank <= 12 ~ "Higher third (Rank 1–12)",
          live_rank <= 23 ~ "Middle third (Rank 13–23)",
          TRUE            ~ "Lower third (Rank 24–35)"
        )
      ) %>%
      arrange(live_rank, desc(live_index))

    adj_live <- clean_adjacent %>%
      filter(lga_code21 %in% df$lga_code21) %>%
      left_join(df %>% select(lga_code_adj = lga_code21, adj_live_index = live_index), by = "lga_code_adj") %>%
      group_by(lga_code21) %>%
      summarise(
        live_neighbours_mean = mean(adj_live_index, na.rm = TRUE),
        .groups = "drop"
      )

    df %>% left_join(adj_live, by = "lga_code21")
  })

  s3_bar_levels <- reactive({
    rev(s3_live_index()$lga_name21)
  })

  output$s3_index_bar <- renderPlot({
    df  <- s3_live_index()
    lvl <- s3_bar_levels()
    sel <- input$s3_selected_lga

    long_df <- df %>%
      select(
        lga_name21, dominant_sector, live_index,
        Density        = pts_density,
        `Per resident` = pts_resident,
        Weekday        = pts_weekday,
        Modes          = pts_modes
      ) %>%
      pivot_longer(
        cols = c(Density, `Per resident`, Weekday, Modes),
        names_to = "component",
        values_to = "points"
      ) %>%
      mutate(
        component  = factor(component, levels = c("Density", "Per resident", "Weekday", "Modes")),
        lga_name21 = factor(lga_name21, levels = lvl),
        is_sel     = (as.character(lga_name21) == sel)
      )

    tot_df <- df %>%
      mutate(
        lga_name21   = factor(lga_name21, levels = lvl),
        sector_short = factor(str_remove(as.character(dominant_sector), " Melbourne"), levels = c("Inner", "Middle", "Outer")),
        is_sel       = (as.character(lga_name21) == sel)
      )

    ggplot(long_df, aes(x = points, y = lga_name21, fill = component)) +
      geom_col(aes(alpha = if_else(is_sel, 1, 0.85)), width = 0.72) +
      scale_alpha_identity() +
      scale_fill_manual(values = PAL_COMPONENT, name = "Components:") +
      geom_col(
        data = tot_df %>% filter(is_sel),
        aes(x = live_index, y = lga_name21),
        inherit.aes = FALSE,
        fill = NA, color = "#1B365D", linewidth = 0.95, width = 0.72
      ) +
      geom_point(
        data = tot_df,
        aes(x = -2.2, y = lga_name21, color = sector_short),
        inherit.aes = FALSE,
        size = 2.6
      ) +
      scale_color_manual(values = PAL_SECTOR, name = "Sector dot:") +
      guides(
        fill  = guide_legend(nrow = 1, order = 1),
        color = guide_legend(nrow = 1, order = 2)
      ) +
      geom_text(
        data = tot_df,
        aes(x = live_index + 1.4, y = lga_name21, label = sprintf("%.1f", live_index),
            fontface = if_else(is_sel, "bold", "plain")),
        inherit.aes = FALSE,
        hjust = 0, size = 3.1, color = "#2C3E50"
      ) +
      scale_x_continuous(limits = c(-4.5, 109), breaks = seq(0, 100, 20), expand = c(0, 0)) +
      labs(x = "Weighted composite index (0–100 scale)", y = NULL) +
      theme_minimal(base_size = 10.8) +
      theme(
        legend.position = "top",
        legend.justification = "left",
        legend.box = "vertical",
        legend.margin = margin(0, 0, 2, 0),
        legend.spacing.y = unit(2, "pt"),
        legend.text = element_text(size = 9),
        legend.title = element_text(size = 9, face = "bold"),
        plot.margin = margin(8, 16, 8, 8),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.y = element_text(
          size = 9.2,
          face = if_else(lvl == sel, "bold", "plain"),
          color = if_else(lvl == sel, "#1B365D", "#34495E")
        )
      )
  })

  observeEvent(input$s3_bar_click, {
    lvl <- s3_bar_levels()
    if (length(lvl) == 0 || is.null(input$s3_bar_click$y)) return()
    idx <- round(input$s3_bar_click$y)
    if (idx >= 1 && idx <= length(lvl)) {
      updateSelectInput(session, "s3_selected_lga", selected = lvl[idx])
    }
  })

  output$s3_profile_card <- renderUI({
    df <- s3_live_index()
    r  <- df %>% filter(lga_name21 == input$s3_selected_lga)
    validate(need(nrow(r) == 1, "Select an LGA to view its profile."))

    name_note <- if (r$lga_name21 != r$lga_name24) {
      tags$span(class = "small text-muted", sprintf(" (ASGS 2024: %s)", r$lga_name24))
    } else NULL

    diff_nb <- r$live_index - r$live_neighbours_mean
    diff_txt <- if (is.na(diff_nb)) {
      "No neighbours in study set"
    } else if (diff_nb >= 0) {
      sprintf("+%.1f pts above neighbours' mean", diff_nb)
    } else {
      sprintf("%.1f pts below neighbours' mean", diff_nb)
    }

    flag_ui <- if (r$data_flags != "None") {
      tags$div(class = "mb-2", tags$span(class = "flag-pill", paste("Data flag:", r$data_flags)))
    } else {
      tags$div(class = "mb-2", tags$span(class = "info-pill", "No data quality flags"))
    }

    he_note <- if (r$lga_name21 == "Darebin") "Not available (outlier = 100 flagged)" else "Not available"

    tagList(
      tags$h5(class = "mb-1 fw-bold text-primary", r$lga_name21, name_note),
      tags$div(
        class = "mb-2",
        tags$span(class = "info-pill", as.character(r$dominant_sector)),
        tags$span(class = "info-pill", r$sector_mix),
        tags$span(class = "info-pill", r$live_tier)
      ),
      flag_ui,

      # 3 crisp non-wrapping KPI tiles
      div(
        class = "profile-kpi-grid",
        div(class = "profile-stat",
            div(class = "val", sprintf("#%d / 35", r$live_rank)),
            div(class = "lbl", sprintf("%.0fth pct", r$live_pct))),
        div(class = "profile-stat",
            div(class = "val", sprintf("%.1f", r$live_index)),
            div(class = "lbl", "Index (0–100)")),
        div(class = "profile-stat",
            div(class = "val", if (is.na(r$live_neighbours_mean)) "—" else sprintf("%.1f", r$live_neighbours_mean)),
            div(class = "lbl", sprintf("Nbrs (%d in set)", r$n_neighbours_in_set)))
      ),
      tags$div(class = "small text-muted mb-3",
               tags$strong("Neighbour context: "), diff_txt,
               if (!is.na(r$neighbours_in_set) && nzchar(r$neighbours_in_set)) paste0(" (", r$neighbours_in_set, ")") else ""),

      tags$h6("Normalised Component Scores (0–100)", class = "fw-bold small text-uppercase text-muted mb-2"),
      mini_bar_html(sprintf("Stop density (%.2f stops/km²)", r$stops_per_sqkm), r$score_density, "#1B4F72"),
      mini_bar_html(sprintf("Stops / 1,000 res. (%.2f)", r$stops_per_1000), r$score_per_resident, "#2E86C1"),
      mini_bar_html(sprintf("Weekday / 1k (%.2f; %.0f%% cov.)", r$weekday_freq_per_1000, r$freq_coverage_pct), r$score_weekday, "#E67E22"),
      mini_bar_html(sprintf("Mode variety (%d: %s)", r$vehicle_types, r$modes_present), r$score_modes, "#8E44AD"),

      hr(class = "my-2"),
      tags$h6("Scale, Demographics & Facility Context (Descriptive Only)", class = "fw-bold small text-uppercase text-muted mb-2"),
      tags$div(
        class = "small",
        tags$p(class = "mb-1",
               tags$strong("Transport scale: "),
               sprintf("%s unique stops (%s in polygon) | %s routes | %g km to CBD | %.1f km²",
                       comma(r$unique_stops), comma(r$stops_in_boundary), comma(r$unique_routes), r$cbd_km, r$sqkm)),
        tags$p(class = "mb-1",
               tags$strong("ABS 2024 Population: "),
               sprintf("%s residents — Age 0–14: %.1f%% | 15–64: %.1f%% | 65+: %.1f%%",
                       comma(r$population_2024), r$pct_0_14, r$pct_15_64, r$pct_65plus)),
        tags$p(class = "mb-0 text-muted",
               tags$strong("Contextual facilities: "),
               sprintf("Education: %s | Higher ed: %s | Health: %s | Public: %s",
                       fmt_fac(r$education), fmt_fac(r$higher_education, he_note),
                       fmt_fac(r$health), fmt_fac(r$public)))
      )
    )
  })

  output$s3_scores_table <- renderDT({
    df <- s3_live_index() %>%
      transmute(
        Rank = live_rank,
        LGA = lga_name21,
        Sector = str_remove(as.character(dominant_sector), " Melbourne"),
        Density = round(score_density, 1),
        `Per Res.` = round(score_per_resident, 1),
        Weekday = round(score_weekday, 1),
        Modes = round(score_modes, 1),
        `Live Index` = round(live_index, 1),
        `Freq Cov %` = freq_coverage_pct,
        Flags = data_flags
      )

    datatable(
      df,
      rownames = FALSE,
      selection = "single",
      options = list(pageLength = 10, dom = "ftp", scrollX = TRUE)
    ) %>%
      formatStyle("Density",    background = styleColorBar(c(0, 100), "#D4E6F1"), backgroundSize = "92% 72%", backgroundRepeat = "no-repeat", backgroundPosition = "center") %>%
      formatStyle("Per Res.",   background = styleColorBar(c(0, 100), "#D6EAF8"), backgroundSize = "92% 72%", backgroundRepeat = "no-repeat", backgroundPosition = "center") %>%
      formatStyle("Weekday",    background = styleColorBar(c(0, 100), "#FDEBD0"), backgroundSize = "92% 72%", backgroundRepeat = "no-repeat", backgroundPosition = "center") %>%
      formatStyle("Modes",      background = styleColorBar(c(0, 100), "#EBDEF0"), backgroundSize = "92% 72%", backgroundRepeat = "no-repeat", backgroundPosition = "center") %>%
      formatStyle("Live Index", background = styleColorBar(c(0, 100), "#A3E4D7"), backgroundSize = "92% 72%", backgroundRepeat = "no-repeat", backgroundPosition = "center", fontWeight = "bold")
  })

  observeEvent(input$s3_scores_table_rows_selected, {
    sel_row <- input$s3_scores_table_rows_selected
    if (length(sel_row) == 1) {
      lga_clicked <- s3_live_index()$lga_name21[sel_row]
      updateSelectInput(session, "s3_selected_lga", selected = lga_clicked)
    }
  })

  output$s3_sens_table <- renderDT({
    datatable(
      ta3_sensitivity_summary %>%
        transmute(
          Scenario = scenario_name,
          `Spearman ρ` = sprintf("%.3f", spearman_rho),
          `Max Rank Shift` = max_rank_move,
          `Top 3 LGAs` = top_3,
          `Bottom 3 LGAs` = bottom_3
        ),
      rownames = FALSE,
      options = list(dom = "t", pageLength = 6, scrollX = TRUE)
    )
  })

  # ============================================================================
  # TAB 2: PURPOSE AND DESIGN
  # ============================================================================
  output$task_abstraction_table <- renderDT({
    tbl <- tibble::tibble(
      Task = c("TA1 — Scale", "TA2 — Fair Comparison", "TA3 — Overall Position"),
      `Data Form` = c("Raw value (simple counts)", "Processed value (rates, densities, ranks)", "Normalised / indexed value (0–100)"),
      Action = c("Compare", "Compare & Relate", "Rank & Identify"),
      Target = c(
        "Unique physical stops and unique routes per LGA, broken down by transport mode (Bus, Tram, Train)",
        "Stops per km², stops per 1,000 residents, and weekday service per 1,000 residents across LGAs, related to CBD distance",
        "LGAs on a combined 0–100 public transport service index and the four component scores driving each rank"
      ),
      `Investigation Question` = c(
        "Which LGAs have the most and fewest public transport stops/routes, which modes serve them, and where are the stops located?",
        "Once resident population and land area are accounted for, which areas have more or less service, and does service fall with distance from the CBD?",
        "Taking density, per-resident supply, weekday frequency, and mode variety together, which LGAs rank highest/lowest and how sensitive is the ranking to weighting choices?"
      )
    )
    datatable(tbl, rownames = FALSE, options = list(dom = "t", pageLength = 5, scrollX = TRUE))
  })

  output$idiom_table <- renderDT({
    tbl <- tibble::tibble(
      Step = c("Step 1 (TA1)", "Step 1 (TA1)", "Step 2 (TA2)", "Step 2 (TA2)", "Step 2 (TA2)", "Step 3 (TA3)", "Step 3 (TA3)"),
      `Visual Idiom` = c(
        "Sorted Horizontal Stacked Bar Chart",
        "Interactive Point Map of Stops (Leaflet)",
        "5-Class Choropleth Map (Leaflet)",
        "Bubble / Scatter Plot vs. CBD Distance",
        "Rank-Shift Dumbbell Chart (Raw vs. Fair)",
        "Interactive Weighted Stacked Bar Ranking + Weight Sliders",
        "LGA Profile Card + Data-Bar Score Table + Sensitivity Table"
      ),
      `Intended Use` = c(
        "Compare total unique stops/routes across LGAs while showing exact mode composition",
        "Show spatial clustering of bus, tram, and train stops inside LGA boundaries",
        "Reveal broad inner-to-outer geographic patterns for population- or area-adjusted rates",
        "Show how service density and rates decline with straight-line distance from Melbourne CBD",
        "Make visible how adjusting for area/population reshuffles raw-count rankings",
        "Combine four unlike indicators on a 0–100 scale and let users test weighting judgements",
        "Inspect individual LGA standing, neighbour mean, age mix, facilities, and rank robustness"
      ),
      `Justification & Risks Managed` = c(
        "Aligned bars on a common baseline give highest quantitative accuracy; exclusive stop labels prevent double-counting. Risk: big totals look 'better' -> reading tip directs users to Step 2.",
        "Canvas point layer with LGA boundary highlight shows where stops concentrate (e.g. tram core vs outer corridors) without confusing point density with LGA averages.",
        "Sequential 5-class palette highlights spatial clusters; tooltips always report frequency coverage % and partial-boundary flags to avoid misinterpretation.",
        "Encodes CBD distance (x), fair rate (y), population (size), and sector (colour) without splitting LGA metrics by sector overlap. Explicitly notes distance is Euclidean, not travel time.",
        "Pairing open (raw) and filled (fair) ranks makes the bias of raw counts immediately obvious to non-technical audiences.",
        "Stacked component points reveal why an LGA ranks where it does; live sliders prove rankings depend on subjective priorities and are relative positions, not absolute quality.",
        "Contextualises each LGA against its adjacent neighbours and shows missing facility values explicitly as 'Not available' (never 0)."
      )
    )
    datatable(tbl, rownames = FALSE, options = list(dom = "t", pageLength = 10, scrollX = TRUE))
  })

  # ============================================================================
  # TAB 3: RAW DATA
  # ============================================================================
  output$raw_data_table <- renderDT({
    tbl <- tibble::tibble(
      Dataset = c(
        "32350DS0003_2024.xlsx (Table 3)",
        "LGA_2021_LGA_2024.csv",
        "lga_area.csv",
        "lga_area.geojson",
        "lga_details.csv",
        "lga_adjacents.csv",
        "lga_sector.csv",
        "lga_stops_routes.csv",
        "routes_city_freq.csv",
        "stops.geojson"
      ),
      Source = c(
        "External — Australian Bureau of Statistics (ABS, Aug 2025 release)",
        "Provided (ABS ASGS concordance)",
        "Provided (CSE2DV)",
        "Provided (CSE2DV)",
        "Provided (CSE2DV)",
        "Provided (CSE2DV)",
        "Provided (CSE2DV)",
        "Provided (PTV)",
        "Provided (PTV)",
        "Provided (PTV)"
      ),
      `ASGS Version` = c("2024", "2021 -> 2024", "2021", "2021", "2021", "2021", "2021", "2021", "Route-level", "2021 (Mesh Block)"),
      `Raw Rows x Cols` = c(
        "547 LGAs (Aus) -> 80 (Vic) x 21",
        "565 x 4",
        "36 x 4",
        "36 polygons x 5",
        "35 x 6",
        "174 x 4",
        "41 x 5",
        "41,188 (80 LGAs) x 7",
        "453 x 6",
        "28,977 points x 7"
      ),
      `Role in Project` = c(
        "2024 resident population & broad age groups (0–14, 15–64, 65+) for per-resident denominators and context",
        "Bridges ASGS 2021 transport files to ASGS 2024 ABS population (resolves Moreland 25250 -> Merri-bek 24700)",
        "Selected 36-LGA scope, land area (km²), and straight-line distance to Melbourne CBD",
        "LGA boundary polygons for Step 1/2 Leaflet maps, CBD distance check, and point-in-polygon validation",
        "Supporting contextual facility counts (education, higher ed, health, public); excluded from index",
        "Neighbouring LGA pairs used for Step 3 neighbour-mean comparison in the LGA Profile Card",
        "Broad Inner / Middle / Outer sector overlaps; collapsed to dominant sector + mix for colour/context only",
        "Core public transport stop-route table; filtered to scope, de-duplicated, counted as unique stops & routes",
        "Daily, weekday, and weekend route frequencies joined via composite key (vehicle | route_number | route_name)",
        "Raw physical stop coordinates (lon/lat) for Step 1 stop map and partial-boundary verification"
      )
    )
    datatable(tbl, rownames = FALSE, options = list(dom = "t", pageLength = 10, scrollX = TRUE))
  })

  # ============================================================================
  # TAB 4: PREPROCESSING ISSUES
  # ============================================================================
  output$preprocessing_table <- renderDT({
    datatable(
      issue_log %>%
        rename(
          ID = id,
          Category = group,
          File = file,
          `Issue Found` = issue,
          `How Detected` = how_detected,
          `Why It Matters` = why_it_matters,
          `Treatment Applied` = treatment,
          `Why Reasonable` = why_reasonable
        ),
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 15, dom = "ftip", scrollX = TRUE)
    )
  })

  output$ev_checks_table <- renderDT({
    datatable(
      checks_summary %>% rename(`Recommended Check` = check, `Verified Finding` = finding),
      rownames = FALSE,
      options = list(dom = "t", pageLength = 12, scrollX = TRUE)
    )
  })

  output$ev_structure_table <- renderDT({
    datatable(
      prep_evidence$structure_summary,
      rownames = FALSE,
      options = list(dom = "t", pageLength = 10, scrollX = TRUE)
    )
  })

  output$ev_repair_table <- renderDT({
    datatable(
      prep_evidence$repair_log,
      rownames = FALSE,
      options = list(dom = "t", pageLength = 5, scrollX = TRUE)
    )
  })

  output$ev_pop_table <- renderDT({
    datatable(
      prep_evidence$pop_totals %>% mutate(residents = comma(residents)),
      rownames = FALSE,
      options = list(dom = "t", pageLength = 5)
    )
  })

  output$ev_freq_table <- renderDT({
    datatable(
      prep_evidence$link_summary,
      rownames = FALSE,
      options = list(dom = "t", pageLength = 5)
    )
  })

  output$ev_boundary_table <- renderDT({
    datatable(
      prep_evidence$mismatch %>%
        filter(outside_polygon > 0) %>%
        transmute(
          LGA = lga_name21,
          `Supplied Area (km²)` = round(sqkm, 2),
          `Total Stops` = stops,
          `Inside Polygon` = inside_lga_polygon,
          `Outside Polygon` = outside_polygon,
          `% Outside` = pct_outside
        ),
      rownames = FALSE,
      options = list(dom = "t", pageLength = 10)
    )
  })

  # ============================================================================
  # TAB 5: PROCESSED DATA
  # ============================================================================
  output$processed_table_list <- renderDT({
    tbl <- tibble::tibble(
      `Processed Table` = c(
        "ta1_lga_scale.rds / .csv",
        "ta1_stops_by_mode_long.rds",
        "ta1_routes_by_mode_long.rds",
        "ta1_stops_map.rds",
        "ta2_lga_fair.rds / .csv",
        "ta3_lga_index.rds / .csv",
        "ta3_sensitivity.rds / .csv",
        "clean_lga_base.rds / .csv"
      ),
      Dimensions = c("35 x 22", "140 x 5", "105 x 5", "21,383 x 13", "35 x 38", "35 x 58", "35 x 14", "36 x 27"),
      `Used In` = c(
        "Tab 1 (Step 1), Tab 5",
        "Tab 1 (Step 1 stacked bar — stops)",
        "Tab 1 (Step 1 stacked bar — routes)",
        "Tab 1 (Step 1 Leaflet stop map)",
        "Tab 1 (Step 2 map, scatter, dumbbell), Tab 5",
        "Tab 1 (Step 3 index, profile, score table), Tab 5",
        "Tab 1 (Step 3 sensitivity analysis), Tab 5",
        "Audit base table & Task 2A input (incl. Unincorporated Vic)"
      ),
      Purpose = c(
        "Raw unique stop and unique route counts broken down by mutually exclusive mode groups",
        "Long-format exclusive stop mode breakdown (Bus only, Tram only, Train only, Shared) summing exactly to unique_stops",
        "Long-format route mode breakdown (Bus, Tram, Train) summing exactly to unique_routes",
        "De-duplicated stop coordinates with LGA, mode group, and route count for spatial point mapping",
        "Processed rates (stops/km², stops/1,000, weekday freq/1,000), frequency coverage %, and raw vs. fair ranks",
        "0–100 min–max component scores, default equal-weight index, percentile, tier, neighbour means, age mix, and data flags",
        "Per-LGA rank range (min, max, range) across 6 weighting scenarios (S0–S5)",
        "Cleaned Task 1B LGA base combining repaired area/distance, ABS 2024 population, dominant sector, and flags"
      )
    )
    datatable(tbl, rownames = FALSE, options = list(dom = "t", pageLength = 10, scrollX = TRUE))
  })

  t5_active_df <- reactive({
    switch(
      input$t5_table_choice,
      "ta1" = ta1_lga_scale %>%
        transmute(
          Code21 = lga_code21, LGA = lga_name21, Sector = str_remove(as.character(dominant_sector), " Melbourne"),
          `Stop-Route Rows` = stop_route_records, `Unique Stops` = unique_stops,
          `In-Polygon Stops` = stops_in_boundary, `Bus Only` = bus_only_stops,
          `Tram Only` = tram_only_stops, `Train Only` = train_only_stops,
          `Shared` = shared_stops, `Unique Routes` = unique_routes,
          Modes = vehicle_types
        ),
      "ta2" = ta2_lga_fair %>%
        transmute(
          LGA = lga_name21, Sector = str_remove(as.character(dominant_sector), " Melbourne"),
          `Pop 2024` = population_2024, `Area km²` = round(sqkm, 1), `CBD km` = cbd_km,
          `Stops/km²` = round(stops_per_sqkm, 2), `Stops/1k` = round(stops_per_1000, 2),
          `Wkday/1k` = round(weekday_freq_per_1000, 2), `Cov %` = freq_coverage_pct,
          `Raw Rk` = rank_raw_stops, `Dens Rk` = rank_stops_per_sqkm,
          `Res Rk` = rank_stops_per_1000, `Wkday Rk` = rank_weekday_per_1000
        ),
      "ta3" = ta3_lga_index %>%
        transmute(
          Rank = index_rank, LGA = lga_name21, Sector = str_remove(as.character(dominant_sector), " Melbourne"),
          `Density` = round(score_density, 1),
          `Per Res` = round(score_per_resident, 1),
          `Weekday` = round(score_weekday, 1),
          `Modes` = round(score_modes, 1),
          `Index` = round(index_equal, 1),
          `Pct` = index_percentile,
          `Nbrs Mean` = round(neighbours_mean_index, 1),
          `65+ %` = round(pct_65plus, 1),
          Flags = data_flags
        ),
      "sens" = ta3_sensitivity %>%
        rename(
          Code21 = lga_code21, LGA = lga_name21, Sector = dominant_sector,
          `Eq Rk` = equal_rank, `Eq Idx` = equal_index,
          `Best Rk` = min_rank, `Worst Rk` = max_rank, `Range` = rank_range,
          `Mean Rk` = mean_rank
        ),
      "base" = clean_lga_base %>%
        transmute(
          Code21 = lga_code21, LGA21 = lga_name21, Code24 = lga_code24, LGA24 = lga_name24,
          `Area km²` = round(sqkm, 2), `CBD km` = cbd_km, `CBD Flag` = cbd_km_flag,
          `Pop 2024` = population_2024, Sector = str_remove(as.character(dominant_sector), " Melbourne"),
          `Special` = is_special_record, `Partial` = partial_boundary
        )
    )
  })

  output$t5_table_desc <- renderUI({
    txt <- switch(
      input$t5_table_choice,
      "ta1"  = "TA1 processed table: raw unique stop counts (mutually exclusive modes) and unique route counts for the 35 comparable LGAs.",
      "ta2"  = "TA2 processed table: population- and area-adjusted rates, route frequency coverage %, and raw vs. fair rankings.",
      "ta3"  = "TA3 processed table: 0–100 min–max component scores, equal-weight composite index, neighbour means, age mix, and data quality flags.",
      "sens" = "TA3 sensitivity table: each LGA's rank across the 6 weighting scenarios (S0–S5) showing rank range and stability.",
      "base" = "Task 1B cleaned base table: all 36 selected LGAs including Unincorporated Vic (flagged as is_special_record = TRUE)."
    )
    p(class = "small text-muted mb-2", txt)
  })

  output$main_processed_table <- renderDT({
    datatable(
      t5_active_df(),
      rownames = FALSE,
      options = list(pageLength = 15, dom = "ftip", scrollX = TRUE)
    )
  })

  output$t5_download_csv <- downloadHandler(
    filename = function() {
      paste0("melbourne_pt_", input$t5_table_choice, "_processed.csv")
    },
    content = function(file) {
      write_csv(t5_active_df(), file)
    }
  )
}

shinyApp(ui, server)
