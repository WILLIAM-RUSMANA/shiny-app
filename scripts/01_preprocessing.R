# ==============================================================================
# 01_preprocessing.R
# Reproduces CSE2DV Assessment 2 - Task 1B Data Preprocessing
# Author: William Ekapanna Rusmana
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(readxl)
  library(stringr)
  library(sf)
})

RAW <- "data_raw"
OUT <- "data_processed"
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

cat("=== Step 1: Data Inventory & Structural Field Checks ===\n")

inventory <- tibble::tribble(
  ~file,                   ~source,                       ~expected_cols, ~expected_rows, ~expected_basis,
  "LGA_2021_LGA_2024.csv", "Provided (ABS ASGS mapping)",  4L, NA_integer_,  "ABS concordance for all Australian LGAs (no stated row count)",
  "lga_area.csv",          "Provided",                     4L, 36L,          "One row per selected LGA = 36 features in lga_area.geojson (35 LGAs + Unincorporated Vic)",
  "lga_details.csv",       "Provided",                     6L, 35L,          "Metadata: Unincorporated Vic is NOT included, so 36 - 1 = 35",
  "lga_adjacents.csv",     "Provided",                     4L, NA_integer_,  "One row per LGA-neighbour pair (no stated row count)",
  "lga_sector.csv",        "Provided",                     5L, 41L,          "36 LGAs + 5 LGAs that straddle two sectors (Darebin, Manningham, Moonee Valley, Moreland, Stonnington)",
  "lga_stops_routes.csv",  "Provided (PTV)",               7L, NA_integer_,  "Stop-route records for all of Victoria (no stated row count)",
  "routes_city_freq.csv",  "Provided (PTV)",               6L, NA_integer_,  "One row per route (no stated row count)"
)

field_check <- function(f, expected_cols) {
  p  <- file.path(RAW, f)
  nf <- count.fields(p, sep = ",", quote = "\"", blank.lines.skip = FALSE, comment.char = "")
  tibble::tibble(
    file = f,
    lines_incl_header = length(nf),
    header_fields = nf[1],
    expected_cols = expected_cols,
    lines_with_wrong_field_count = sum(nf != expected_cols),
    all_ok = all(nf == expected_cols)
  )
}

structure_summary <- bind_rows(lapply(seq_len(nrow(inventory)), function(i) {
  field_check(inventory$file[i], inventory$expected_cols[i])
}))
print(structure_summary)

# Targeted comma repair for S1 (lga_area.csv) and S2 (lga_sector.csv)
read_repaired <- function(f, expected_cols) {
  p  <- file.path(RAW, f)
  ln <- readLines(p, encoding = "UTF-8", warn = FALSE)
  nf <- count.fields(p, sep = ",", quote = "\"", blank.lines.skip = FALSE, comment.char = "")
  bad <- which(nf != expected_cols)
  fixed <- ln
  fixed[bad] <- str_replace_all(ln[bad], ",(\\d{1,3}),(\\d{3})(?=(\\.\\d+)?(,|$))", ",\\1\\2")
  stopifnot(all(count.fields(textConnection(fixed), sep = ",", quote = "\"", blank.lines.skip = FALSE) == expected_cols))
  list(
    data = read_csv(
      I(paste(fixed, collapse = "\n")),
      col_types = cols(.default = col_character()),
      na = character(),
      show_col_types = FALSE,
      progress = FALSE
    ),
    log = tibble::tibble(file = f, line_no = bad, before = ln[bad], after = fixed[bad])
  )
}

area_r   <- read_repaired("lga_area.csv", 4)
sector_r <- read_repaired("lga_sector.csv", 5)

to_num <- function(x, what) {
  v <- suppressWarnings(as.numeric(x))
  lost <- sum(is.na(v) & !(x %in% c("", NA)))
  if (lost > 0) stop(what, ": ", lost, " non-blank values could not be converted")
  v
}

area <- area_r$data %>%
  mutate(sqkm = to_num(sqkm, "area.sqkm"), cbd_euclidean_km = to_num(cbd_euclidean_km, "area.cbd"))

sector <- sector_r$data %>%
  mutate(lga_sqkm = to_num(lga_sqkm, "sector.sqkm"), lga_part_sqkm_pct = to_num(lga_part_sqkm_pct, "sector.pct"))

details <- read_csv(file.path(RAW, "lga_details.csv"), col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE) %>%
  mutate(across(c(education, higher_education, health, public), ~ to_num(.x, "details")))

adj     <- read_csv(file.path(RAW, "lga_adjacents.csv"), col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE)
map2124 <- read_csv(file.path(RAW, "LGA_2021_LGA_2024.csv"), col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE)
sr_raw  <- read_csv(file.path(RAW, "lga_stops_routes.csv"), col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE)
freq    <- read_csv(file.path(RAW, "routes_city_freq.csv"), col_types = cols(.default = col_character()), na = character(), show_col_types = FALSE) %>%
  mutate(across(c(daily_freq, weekday_freq, weekend_freq), ~ to_num(.x, "freq")))

cat("=== Step 2: Spatial Checks (CBD Distance & Point-in-Polygon) ===\n")

lga_geo_raw <- st_read(file.path(RAW, "lga_area.geojson"), quiet = TRUE)
slv  <- st_sfc(st_point(c(144.9653, -37.8097)), crs = 4326) %>% st_transform(7899)
lga_sf <- lga_geo_raw %>% st_transform(7899)
cent <- suppressWarnings(st_centroid(st_geometry(lga_sf)))

cbd_check <- st_drop_geometry(lga_geo_raw) %>%
  transmute(
    lga_code21 = as.character(lga_code21),
    lga_name21 = as.character(lga_name21),
    geojson_km = as.numeric(cbd_euclidean_km),
    recomputed_km = round(as.numeric(st_distance(cent, slv)) / 1000, 1)
  ) %>%
  left_join(area %>% select(lga_code21, csv_km = cbd_euclidean_km), by = "lga_code21") %>%
  mutate(csv_minus_recomputed = round(csv_km - recomputed_km, 1))

cat("Largest |difference| excluding Melbourne:",
    max(abs(cbd_check$csv_minus_recomputed[cbd_check$lga_name21 != "Melbourne"])), "km\n")

# Missing values summary before cleaning
miss_cols <- function(df, name) {
  tibble::tibble(
    table = name,
    column = names(df),
    n_missing = sapply(df, function(x) sum(is.na(x) | str_trim(as.character(x)) == "")),
    n_rows = nrow(df)
  ) %>% filter(n_missing > 0)
}

missing_summary <- bind_rows(
  miss_cols(area, "lga_area"),
  miss_cols(details, "lga_details"),
  miss_cols(sector, "lga_sector"),
  miss_cols(adj, "lga_adjacents"),
  miss_cols(map2124, "LGA_2021_LGA_2024"),
  miss_cols(freq %>% mutate(route_number = if_else(route_number == "", NA_character_, route_number)), "routes_city_freq"),
  miss_cols(sr_raw, "lga_stops_routes (raw, all Victoria)")
) %>%
  mutate(pct_missing = round(100 * n_missing / n_rows, 1))

cat("=== Step 3: Adjacency Recovery (Wyndham code 27260) ===\n")
name_to_code <- area %>% select(lga_name21, code_from_area = lga_code21)
adj_clean <- adj %>%
  left_join(name_to_code, by = "lga_name21") %>%
  mutate(lga_code21 = if_else(lga_code21 == "", code_from_area, lga_code21)) %>%
  select(lga_code21, lga_name21, lga_code_adj, lga_name_adj)
stopifnot(sum(adj_clean$lga_code21 == "") == 0)

cat("=== Step 4: ABS 2024 Table 3 Population & ASGS 2021->2024 Linkage ===\n")
abs_path <- file.path(RAW, "32350DS0003_2024.xlsx")
raw_abs  <- read_excel(abs_path, sheet = "Table 3", col_names = FALSE, .name_repair = "minimal")
hdr <- as.character(unlist(raw_abs[6, ]))
hdr[1:4] <- c("st_code", "st_name", "lga_code24", "lga_name24")
abs_all <- raw_abs[8:nrow(raw_abs), ]
names(abs_all) <- hdr

australia_total <- abs_all %>%
  filter(if_any(everything(), ~ str_detect(as.character(.x), "Total Persons Australia"))) %>%
  pull(`Total persons`) %>%
  as.numeric()

abs_lga <- abs_all %>%
  filter(!is.na(lga_code24), str_detect(lga_code24, "^[0-9]+$")) %>%
  mutate(across(5:ncol(.), ~ to_num(.x, "ABS")))

age_cols <- names(abs_lga)[5:22]
stopifnot(all(rowSums(abs_lga[, age_cols]) == abs_lga$`Total persons`))
stopifnot(sum(abs_lga$`Total persons`) == australia_total)

vic <- abs_lga %>% filter(st_code == "2")
stopifnot(!any(duplicated(map2124$LGA_CODE_2021)), !any(duplicated(map2124$LGA_CODE_2024)))

lga_pop <- area %>%
  select(lga_code21, lga_name21) %>%
  left_join(map2124, by = c("lga_code21" = "LGA_CODE_2021")) %>%
  left_join(vic %>% select(-st_code, -st_name), by = c("LGA_CODE_2024" = "lga_code24"))

stopifnot(sum(is.na(lga_pop$`Total persons`)) == 0)

pop_totals <- tibble::tibble(
  step = c(
    "ABS Table 3: all of Australia (published total)",
    "Victoria only (80 LGAs)",
    "36 selected LGAs (via 2021->2024 mapping)",
    "35 LGAs used for comparison (Unincorporated Vic removed)"
  ),
  lgas = c(nrow(abs_lga), nrow(vic), nrow(lga_pop), nrow(lga_pop) - 1L),
  residents = c(
    australia_total,
    sum(vic$`Total persons`),
    sum(lga_pop$`Total persons`),
    sum(lga_pop$`Total persons`[lga_pop$lga_name21 != "Unincorporated Vic"])
  )
)
print(pop_totals)

cat("=== Step 5: Stop-Routes De-duplication & Route Frequency Linkage ===\n")
sr_in <- sr_raw %>% filter(lga_code21 %in% area$lga_code21)
n_exact_dups <- sum(duplicated(sr_in))
sr_clean <- sr_in %>%
  distinct() %>%
  mutate(route_key = paste(vehicle, route_number, route_name, sep = " | "))

freq_key <- freq %>%
  mutate(route_key = paste(vehicle, route_number, route_name, sep = " | "))

stopifnot(sum(duplicated(freq_key$route_key)) == 0)

routes_in <- sr_clean %>%
  distinct(route_key, vehicle, route_number, route_name) %>%
  left_join(freq_key %>% select(route_key, daily_freq, weekday_freq, weekend_freq), by = "route_key")

link_summary <- routes_in %>%
  group_by(vehicle) %>%
  summarise(
    routes_in_scope = n(),
    with_frequency = sum(!is.na(daily_freq)),
    without_frequency = sum(is.na(daily_freq)),
    pct_without = round(100 * mean(is.na(daily_freq)), 1),
    .groups = "drop"
  ) %>%
  bind_rows(
    summarise(
      routes_in,
      vehicle = "All",
      routes_in_scope = n(),
      with_frequency = sum(!is.na(daily_freq)),
      without_frequency = sum(is.na(daily_freq)),
      pct_without = round(100 * mean(is.na(daily_freq)), 1)
    )
  )
print(link_summary)

cat("=== Step 6: Stop Locations Point-in-Polygon Check ===\n")
pts_raw   <- st_read(file.path(RAW, "stops.geojson"), quiet = TRUE) %>% st_transform(7899)
pts_dedup <- pts_raw %>%
  mutate(stop_id = as.character(stop_id)) %>%
  arrange(ogc_fid) %>%
  distinct(stop_id, .keep_all = TRUE)

claim  <- sr_clean %>% distinct(stop_id, lga_code21)
pts_in <- pts_dedup %>% inner_join(claim, by = "stop_id")

hit <- st_intersects(pts_in, lga_sf)
pts_in$lga_code_polygon <- vapply(
  hit,
  function(i) if (length(i)) as.character(lga_sf$lga_code21[i[1]]) else NA_character_,
  character(1)
)
pts_in$in_boundary <- !is.na(pts_in$lga_code_polygon) & pts_in$lga_code_polygon == pts_in$lga_code21

mismatch <- pts_in %>%
  st_drop_geometry() %>%
  group_by(lga_code21) %>%
  summarise(
    stops = n(),
    inside_lga_polygon = sum(in_boundary),
    outside_polygon = sum(!in_boundary),
    pct_outside = round(100 * mean(!in_boundary), 1),
    .groups = "drop"
  ) %>%
  left_join(area %>% select(lga_code21, lga_name21, sqkm), by = "lga_code21") %>%
  arrange(desc(pct_outside))

cat("Partial-boundary LGAs (>2% outside):\n")
print(mismatch %>% filter(pct_outside > 2) %>% select(lga_name21, sqkm, stops, inside_lga_polygon, outside_polygon, pct_outside))

cat("=== Step 7: Sector Aggregation (Dominant Sector & Mix, No Splitting) ===\n")
sector_levels <- c("Inner Melbourne", "Middle Melbourne", "Outer Melbourne")
sector_wide <- sector %>%
  mutate(sector = factor(sector, levels = sector_levels, ordered = TRUE)) %>%
  group_by(lga_code21) %>%
  arrange(desc(lga_part_sqkm_pct), sector, .by_group = TRUE) %>%
  summarise(
    dominant_sector = first(sector),
    dominant_share = first(lga_part_sqkm_pct),
    sector_split = n() > 1,
    sector_mix = paste0(str_remove(sector, " Melbourne"), " ", round(100 * lga_part_sqkm_pct), "%", collapse = " / "),
    .groups = "drop"
  ) %>%
  mutate(dominant_sector = factor(as.character(dominant_sector), levels = sector_levels, ordered = TRUE))

cat("=== Step 8: Assemble & Save Cleaned Datasets ===\n")
age_idx <- list(`0-14` = 1:3, `15-64` = 4:13, `65+` = 14:18)
lga_pop_age <- lga_pop %>%
  transmute(
    lga_code21,
    population_2024 = `Total persons`,
    pop_0_14   = rowSums(across(all_of(age_cols[age_idx[[1]]]))),
    pop_15_64  = rowSums(across(all_of(age_cols[age_idx[[2]]]))),
    pop_65plus = rowSums(across(all_of(age_cols[age_idx[[3]]])))
  ) %>%
  mutate(
    pct_0_14   = 100 * pop_0_14 / population_2024,
    pct_15_64  = 100 * pop_15_64 / population_2024,
    pct_65plus = 100 * pop_65plus / population_2024
  )

boundary_flag <- mismatch %>%
  transmute(
    lga_code21,
    stops_all = stops,
    stops_in_boundary = inside_lga_polygon,
    pct_stops_outside = pct_outside,
    partial_boundary = pct_outside > 2
  )

clean_lga_base <- area %>%
  left_join(cbd_check %>% select(lga_code21, recomputed_km), by = "lga_code21") %>%
  mutate(
    cbd_km_flag = if_else(lga_name21 == "Melbourne", "replaced (CSV value 50 km is illogical)", "as supplied"),
    cbd_km = if_else(lga_name21 == "Melbourne", round(recomputed_km), cbd_euclidean_km)
  ) %>%
  select(-recomputed_km, -cbd_euclidean_km) %>%
  left_join(
    map2124 %>% select(lga_code21 = LGA_CODE_2021, lga_code24 = LGA_CODE_2024, lga_name24 = LGA_NAME_2024),
    by = "lga_code21"
  ) %>%
  left_join(lga_pop_age, by = "lga_code21") %>%
  left_join(
    details %>%
      mutate(
        higher_education = if_else(lga_name21 == "Darebin" & higher_education == 100, NA_real_, higher_education),
        across(c(education, higher_education, health, public), ~ if_else(lga_name21 == "Melbourne", NA_real_, .x))
      ) %>%
      select(-lga_name21),
    by = "lga_code21"
  ) %>%
  left_join(sector_wide, by = "lga_code21") %>%
  left_join(boundary_flag, by = "lga_code21") %>%
  mutate(
    is_special_record = lga_name21 == "Unincorporated Vic",
    partial_boundary  = coalesce(partial_boundary, FALSE),
    details_available = !is.na(education)
  ) %>%
  arrange(lga_name21)

clean_stop_routes <- sr_clean %>%
  left_join(freq_key %>% select(route_key, daily_freq, weekday_freq, weekend_freq), by = "route_key") %>%
  mutate(freq_matched = !is.na(daily_freq))

clean_routes_freq <- freq_key
clean_sector      <- sector
clean_adjacent    <- adj_clean
clean_stops_pts   <- pts_in %>%
  st_transform(4326) %>%
  mutate(lon = st_coordinates(.)[, 1], lat = st_coordinates(.)[, 2]) %>%
  st_drop_geometry() %>%
  select(stop_id, stop_name, lon, lat, lga_code21, in_boundary)
clean_abs_vic     <- vic %>% select(-st_code, -st_name)

# Prepare lightweight WGS84 polygon layer for fast Leaflet rendering in Shiny
lga_geo_wgs84 <- lga_sf %>%
  mutate(lga_code21 = as.character(lga_code21), lga_name21 = as.character(lga_name21)) %>%
  select(lga_code21, lga_name21) %>%
  st_simplify(dTolerance = 50, preserveTopology = TRUE) %>%
  st_transform(4326)

# Save issue log & evidence
issue_log <- tibble::tribble(
  ~id, ~group, ~file, ~issue, ~how_detected, ~why_it_matters, ~treatment, ~why_reasonable,
  "S1", "Structure", "lga_area.csv", "Yarra Ranges sqkm written as 1,611.9332 (unquoted comma) -> 5 fields instead of 4",
  "count.fields() per line; naive read_csv() gave sqkm = 1 and distance = 611.9 km", "Values shift into wrong columns; area and distance become nonsense",
  "Removed the thousands comma on the flagged line only; re-checked field count", "Validated against lga_area.geojson (1611.934 vs 1611.933 km2)",
  "S2", "Structure", "lga_sector.csv", "Cardinia lga_sqkm written as 1,283 (unquoted comma) -> 6 fields instead of 5",
  "count.fields() per line", "Sector proportion would be read as 283 and the real proportion lost",
  "Same targeted comma repair", "Validated against lga_area.csv (1,282.6 km2, rounds to 1283)",
  "S3", "Structure", "all CSV files", "Numbers and identifiers need correct types; lga_part_sqkm_pct is a 0-1 proportion",
  "Imported everything as text, converted with checks for lost values", "Arithmetic on codes is meaningless; a text 'number' cannot be summed",
  "Codes/ids kept as text; measures and counts converted to numeric; proportion kept as 0-1", "No value lost in conversion (checked)",
  "I1", "Illogical values", "lga_area.csv", "Melbourne is 50 km from the CBD",
  "Compared with geojson value (0) and recomputed distance from polygons (1.9 km)", "Distorts any distance-based chart",
  "Replaced by geometry-derived value (2 km) and flagged", "Same method reproduces other 35 LGAs within 0.6 km",
  "I2", "Illogical values", "lga_details.csv", "Darebin higher_education = 100 (others 0-8)",
  "Outlier rule Q3 + 3 x IQR", "Would dominate totals and any context chart",
  "Set to NA (not guessed) and flagged", "Variable is optional context only; true value cannot be recovered",
  "I3", "Illogical / scope", "multiple", "Unincorporated Vic: 0.18 km2, 964 residents, 2 stop-route records",
  "Profiling area, population and counts", "Rates on a tiny area are unstable and would be an extreme outlier",
  "Kept with flag, excluded from comparison, rankings and index", "Allowed by the brief if justified; keeps an audit trail",
  "M1", "Missing values", "lga_details.csv", "Melbourne has blank counts for all four variables; Unincorporated Vic absent",
  "Blank (empty-string) counting per column", "Blank read as 0 would claim the CBD has no schools or hospitals",
  "NA, shown as 'Not available'; not used in indicators", "Context variables only; no imputation",
  "M2", "Missing values", "lga_stops_routes.csv", "route_number blank for 595 in-scope records; route_name blank for 6",
  "Blank counting per column and by vehicle", "Dropping rows would delete real services; route_name alone is not a safe key",
  "Kept; composite route key vehicle | route_number | route_name", "Metadata: missing route number is not necessarily invalid",
  "M3", "Missing values", "routes_city_freq.csv", "45 of 498 in-scope routes have no frequency record",
  "Left join from stop-route routes to frequency table", "Treating as 0 would punish LGAs served by those routes",
  "Kept as NA; sums use matched routes; coverage reported with each indicator", "Honest about what is known; avoids invented values",
  "M4", "Missing values", "lga_adjacents.csv", "Wyndham rows have no lga_code21 (3 rows)",
  "Blank counting; code/name consistency check", "Wyndham would drop out of any code-based neighbour join",
  "Recovered code 27260 by exact name lookup in lga_area", "Verified by reciprocal rows (Brimbank, Hobsons Bay, Melton list 27260)",
  "L1", "Linkage", "ABS Table 3 vs 2021 files", "ASGS 2021 vs 2024 codes; Moreland (25250) is Merri-bek (24700)",
  "Direct join on code or name: 35 of 36 matched", "Moreland (~186,534 residents) would be lost",
  "Joined through LGA_2021_LGA_2024.csv; verified 36 of 36 matched once", "Prescribed method; zero unmatched",
  "L2", "Linkage", "ABS Table 3", "Population file covers all of Australia (547 LGAs; 80 in Victoria)",
  "Row counts and totals before/after filtering", "Wrong filter would overstate population and mis-scale every rate",
  "Filtered to Victoria then to the 36 LGAs; reconciled totals", "All LGA rows add to the published Australia total (27,194,369)",
  "L3", "Linkage", "lga_stops_routes.csv", "Records vs unique stops; 80 LGAs; 4 exact duplicate rows",
  "Row counts, distinct counts, duplicated()", "Counting rows double-counts stops; extra LGAs break the scope",
  "Filtered to 36 LGAs; removed 4 exact duplicates; unique stops = distinct stop_id, routes = distinct route key", "Counts the right unit for each question",
  "L4", "Linkage", "stops.geojson / lga_area.geojson", "431 duplicate stop points; partial LGA boundaries for Mitchell, Macedon Ranges, Moorabool, Murrindindi",
  "Duplicate stop_id check; point-in-polygon test vs LGA polygons", "Stop density per km2 would be overstated for those LGAs",
  "One point per stop; separate unique_stops and stops_in_boundary; partial_boundary flag", "Each rate divides numbers for the same geography",
  "L5", "Linkage", "lga_sector.csv", "One LGA can have several sector rows (5 LGAs)",
  "Row counts per LGA; shares sum to 1", "A direct join would duplicate LGAs and double-count stops/people",
  "One row per LGA: dominant sector + sector mix; no splitting of indicators by proportion", "Follows the metadata warning on sector proportions"
)

checks <- tibble::tribble(
  ~check, ~finding,
  "Number of rows in each file", paste(sprintf("%s: %s", c("area", "details", "sector", "adjacents", "mapping", "stops_routes", "freq"),
    c(nrow(area), nrow(details), nrow(sector), nrow(adj), nrow(map2124), nrow(sr_raw), nrow(freq))), collapse = "; "),
  "Number of unique LGAs", paste0("area ", n_distinct(area$lga_code21), "; details ", n_distinct(details$lga_code21), "; adjacents ", n_distinct(adj_clean$lga_code21),
    "; stops-routes (raw) ", n_distinct(sr_raw$lga_code21), " -> 36 in scope; ABS Victoria ", nrow(vic)),
  "Missing values by column", "Blanks in route_number (595 in scope), route_name (6), Melbourne facility counts (4), Wyndham adjacency code (3, recovered)",
  "Duplicate rows", paste0(n_exact_dups, " exact duplicate stop-route rows (removed); ", nrow(pts_raw) - n_distinct(pts_raw$stop_id), " duplicate stop points (collapsed)"),
  "Unmatched LGAs after joining", "Direct 2021<->2024 join: 1 unmatched (Moreland); via mapping table: 0",
  "Unmatched route-frequency records", paste0(sum(is.na(routes_in$daily_freq)), " of ", nrow(routes_in), " in-scope routes have no frequency (kept as NA)"),
  "Population total before and after filtering", paste0(format(australia_total, big.mark = ","), " (Australia) -> ", format(sum(vic$`Total persons`), big.mark = ","), " (Victoria) -> ",
    format(sum(lga_pop$`Total persons`), big.mark = ","), " (36 LGAs) -> ", format(sum(lga_pop$`Total persons`[lga_pop$lga_name21 != "Unincorporated Vic"]), big.mark = ","), " (35 comparable LGAs)"),
  "Treatment of Unincorporated Vic", "Kept with is_special_record flag; excluded from comparisons, rankings and index (0.18 km2, 964 residents, 2 records)",
  "Difference between raw and normalised indicators", "Prepared in Task 2A: raw counts (TA1) compared with per-resident, per-km2 & weekday service rates (TA2) and 0-100 composite index (TA3)"
)

saveRDS(clean_lga_base,    file.path(OUT, "clean_lga_base.rds"))
saveRDS(clean_stop_routes, file.path(OUT, "clean_stop_routes.rds"))
saveRDS(clean_routes_freq, file.path(OUT, "clean_routes_freq.rds"))
saveRDS(clean_sector,      file.path(OUT, "clean_sector.rds"))
saveRDS(clean_adjacent,    file.path(OUT, "clean_adjacent.rds"))
saveRDS(clean_stops_pts,   file.path(OUT, "clean_stops_pts.rds"))
saveRDS(clean_abs_vic,     file.path(OUT, "clean_abs_vic.rds"))
saveRDS(lga_geo_wgs84,     file.path(OUT, "lga_geo_wgs84.rds"))
write_csv(clean_lga_base,  file.path(OUT, "clean_lga_base.csv"))
write_csv(issue_log,       file.path(OUT, "preprocessing_issue_log.csv"))
write_csv(checks,          file.path(OUT, "preprocessing_checks_summary.csv"))
saveRDS(
  list(
    structure_summary = structure_summary,
    repair_log        = bind_rows(area_r$log, sector_r$log),
    cbd_check         = cbd_check,
    missing_summary   = missing_summary,
    pop_totals        = pop_totals,
    link_summary      = link_summary,
    mismatch          = mismatch
  ),
  file.path(OUT, "preprocessing_evidence.rds")
)

cat("=== Preprocessing complete! Saved to", OUT, "===\n")
