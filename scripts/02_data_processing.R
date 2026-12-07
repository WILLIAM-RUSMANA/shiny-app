# ==============================================================================
# 02_data_processing.R
# CSE2DV Assessment 2 - Task 2A Data Processing for TA1, TA2, and TA3
# Author: William Ekapanna Rusmana
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
})

IN_DIR  <- "data_processed"
OUT_DIR <- "data_processed"

clean_lga_base    <- readRDS(file.path(IN_DIR, "clean_lga_base.rds"))
clean_stop_routes <- readRDS(file.path(IN_DIR, "clean_stop_routes.rds"))
clean_adjacent    <- readRDS(file.path(IN_DIR, "clean_adjacent.rds"))
clean_stops_pts   <- readRDS(file.path(IN_DIR, "clean_stops_pts.rds"))

# Scope: 35 comparable LGAs (Unincorporated Vic excluded per Task 1B I3)
lga_35 <- clean_lga_base %>% filter(!is_special_record)
stopifnot(nrow(lga_35) == 35)

sr_35 <- clean_stop_routes %>% filter(lga_code21 %in% lga_35$lga_code21)

# ==============================================================================
# TA1: Scale (Raw values - unique stops & unique routes by mode)
# ==============================================================================
cat("=== Building TA1: Scale (Raw Values) ===\n")

# Classify each unique stop_id by its exact transport mode combination
stop_modes <- sr_35 %>%
  group_by(lga_code21, stop_id) %>%
  summarise(
    has_bus   = any(vehicle == "Bus"),
    has_tram  = any(vehicle == "Tram"),
    has_train = any(vehicle == "Train"),
    n_routes  = n_distinct(route_key),
    modes_combo = paste(sort(unique(vehicle)), collapse = " + "),
    .groups = "drop"
  ) %>%
  mutate(
    stop_mode = case_when(
      modes_combo == "Bus"   ~ "Bus only",
      modes_combo == "Tram"  ~ "Tram only",
      modes_combo == "Train" ~ "Train only",
      TRUE                   ~ "Shared (multi-mode)"
    ),
    stop_mode = factor(stop_mode, levels = c("Bus only", "Tram only", "Train only", "Shared (multi-mode)"))
  )

cat("Exact mode combinations across stops:\n")
print(count(stop_modes, modes_combo, stop_mode))

# Count unique stops by stop_mode per LGA (sums exactly to unique_stops)
stops_wide <- stop_modes %>%
  count(lga_code21, stop_mode, name = "n") %>%
  pivot_wider(names_from = stop_mode, values_from = n, values_fill = 0L)

# Ensure all 4 columns exist even if one were 0
for (col in c("Bus only", "Tram only", "Train only", "Shared (multi-mode)")) {
  if (!col %in% names(stops_wide)) stops_wide[[col]] <- 0L
}

stops_wide <- stops_wide %>%
  rename(
    bus_only_stops   = `Bus only`,
    tram_only_stops  = `Tram only`,
    train_only_stops = `Train only`,
    shared_stops     = `Shared (multi-mode)`
  )

# Count unique routes by vehicle per LGA (sums exactly to unique_routes)
routes_wide <- sr_35 %>%
  distinct(lga_code21, vehicle, route_key) %>%
  count(lga_code21, vehicle, name = "n") %>%
  pivot_wider(names_from = vehicle, values_from = n, values_fill = 0L) %>%
  rename(
    bus_routes   = Bus,
    tram_routes  = Tram,
    train_routes = Train
  )

# Summary counts per LGA
ta1_counts <- sr_35 %>%
  group_by(lga_code21) %>%
  summarise(
    stop_route_records = n(),
    unique_stops       = n_distinct(stop_id),
    unique_routes      = n_distinct(route_key),
    vehicle_types      = n_distinct(vehicle),
    modes_present      = paste(sort(unique(vehicle)), collapse = ", "),
    .groups = "drop"
  )

ta1_lga_scale <- lga_35 %>%
  select(
    lga_code21, lga_name21, lga_name24, dominant_sector, sector_mix,
    sqkm, cbd_km, population_2024, stops_in_boundary, partial_boundary
  ) %>%
  left_join(ta1_counts, by = "lga_code21") %>%
  left_join(stops_wide, by = "lga_code21") %>%
  left_join(routes_wide, by = "lga_code21") %>%
  arrange(desc(unique_stops))

# Exact additive integrity checks
stopifnot(all(ta1_lga_scale$bus_only_stops + ta1_lga_scale$tram_only_stops +
              ta1_lga_scale$train_only_stops + ta1_lga_scale$shared_stops == ta1_lga_scale$unique_stops))
stopifnot(all(ta1_lga_scale$bus_routes + ta1_lga_scale$tram_routes +
              ta1_lga_scale$train_routes == ta1_lga_scale$unique_routes))

# Long format tables for stacked bar charts
ta1_stops_by_mode_long <- ta1_lga_scale %>%
  select(lga_code21, lga_name21, dominant_sector, unique_stops,
         `Bus only` = bus_only_stops,
         `Tram only` = tram_only_stops,
         `Train only` = train_only_stops,
         `Shared (Bus + Tram)` = shared_stops) %>%
  pivot_longer(
    cols = c(`Bus only`, `Tram only`, `Train only`, `Shared (Bus + Tram)`),
    names_to = "mode_group",
    values_to = "count"
  ) %>%
  mutate(mode_group = factor(mode_group, levels = c("Bus only", "Tram only", "Train only", "Shared (Bus + Tram)")))

ta1_routes_by_mode_long <- ta1_lga_scale %>%
  select(lga_code21, lga_name21, dominant_sector, unique_routes,
         Bus = bus_routes, Tram = tram_routes, Train = train_routes) %>%
  pivot_longer(
    cols = c(Bus, Tram, Train),
    names_to = "mode_group",
    values_to = "count"
  ) %>%
  mutate(mode_group = factor(mode_group, levels = c("Bus", "Tram", "Train")))

# Stop map table (for TA1 point map)
ta1_stops_map <- clean_stops_pts %>%
  filter(lga_code21 %in% lga_35$lga_code21) %>%
  inner_join(stop_modes, by = c("lga_code21", "stop_id")) %>%
  left_join(lga_35 %>% select(lga_code21, lga_name21, dominant_sector), by = "lga_code21") %>%
  mutate(
    stop_mode_label = if_else(stop_mode == "Shared (multi-mode)", paste0("Shared (", modes_combo, ")"), as.character(stop_mode))
  )

cat("TA1 top 5 by unique stops:\n")
print(ta1_lga_scale %>% select(lga_name21, dominant_sector, unique_stops, unique_routes, vehicle_types) %>% head(5))

# ==============================================================================
# TA2: Fair Comparison (Processed values - rates, densities, ranks)
# ==============================================================================
cat("\n=== Building TA2: Fair Comparison (Processed Values) ===\n")

# Route-level frequency summary per LGA (distinct routes per LGA; missing stays NA)
lga_freq_summary <- sr_35 %>%
  distinct(lga_code21, route_key, daily_freq, weekday_freq, weekend_freq) %>%
  group_by(lga_code21) %>%
  summarise(
    routes_total        = n(),
    routes_with_freq    = sum(!is.na(weekday_freq)),
    routes_missing_freq = sum(is.na(weekday_freq)),
    freq_coverage_pct   = round(100 * routes_with_freq / routes_total, 1),
    daily_freq_sum      = if_else(routes_with_freq > 0, sum(daily_freq, na.rm = TRUE), NA_real_),
    weekday_freq_sum    = if_else(routes_with_freq > 0, sum(weekday_freq, na.rm = TRUE), NA_real_),
    weekend_freq_sum    = if_else(routes_with_freq > 0, sum(weekend_freq, na.rm = TRUE), NA_real_),
    .groups = "drop"
  )

ta2_lga_fair <- ta1_lga_scale %>%
  left_join(lga_freq_summary, by = "lga_code21") %>%
  mutate(
    stops_per_1000         = unique_stops / population_2024 * 1000,
    # Primary density uses stops_in_boundary / sqkm so partial-boundary outer LGAs use matching geography
    stops_per_sqkm         = stops_in_boundary / sqkm,
    # Also retain unadjusted unique_stops / sqkm for transparency
    stops_per_sqkm_all     = unique_stops / sqkm,
    weekday_freq_per_1000  = weekday_freq_sum / population_2024 * 1000,
    daily_freq_per_1000    = daily_freq_sum / population_2024 * 1000,
    weekend_freq_per_1000  = weekend_freq_sum / population_2024 * 1000,
    # Rankings (1 = highest)
    rank_raw_stops         = rank(-unique_stops, ties.method = "min"),
    rank_stops_per_1000    = rank(-stops_per_1000, ties.method = "min"),
    rank_stops_per_sqkm    = rank(-stops_per_sqkm, ties.method = "min"),
    rank_weekday_per_1000  = rank(-weekday_freq_per_1000, ties.method = "min"),
    # Rank shifts (positive = improved rank after fair adjustment)
    shift_stops_per_1000   = rank_raw_stops - rank_stops_per_1000,
    shift_stops_per_sqkm   = rank_raw_stops - rank_stops_per_sqkm,
    shift_weekday_per_1000 = rank_raw_stops - rank_weekday_per_1000,
    low_freq_coverage      = freq_coverage_pct < 85
  ) %>%
  arrange(rank_stops_per_sqkm)

cat("TA2 summary (top 5 by stops per km2):\n")
print(ta2_lga_fair %>% select(lga_name21, cbd_km, stops_per_sqkm, stops_per_1000, weekday_freq_per_1000, freq_coverage_pct) %>% head(5))

cat("LGAs with <85% route frequency coverage:\n")
print(ta2_lga_fair %>% filter(low_freq_coverage) %>% select(lga_name21, routes_total, routes_with_freq, freq_coverage_pct, partial_boundary))

# ==============================================================================
# TA3: Overall Position (Normalised 0-100 composite index & sensitivity test)
# ==============================================================================
cat("\n=== Building TA3: Overall Position (Normalised 0-100 Index) ===\n")

minmax_100 <- function(x) {
  rng <- range(x, na.rm = TRUE)
  if (diff(rng) == 0) return(rep(50, length(x)))
  (x - rng[1]) / (rng[2] - rng[1]) * 100
}

ta3_core <- ta2_lga_fair %>%
  left_join(
    lga_35 %>% select(
      lga_code21, pop_0_14, pop_15_64, pop_65plus, pct_0_14, pct_15_64, pct_65plus,
      education, higher_education, health, public, details_available, cbd_km_flag, pct_stops_outside
    ),
    by = "lga_code21"
  ) %>%
  mutate(
    score_density      = minmax_100(stops_per_sqkm),
    score_per_resident = minmax_100(stops_per_1000),
    score_weekday      = minmax_100(weekday_freq_per_1000),
    score_modes        = minmax_100(vehicle_types),
    # Default equal-weight (25% each) composite index
    index_equal        = 0.25 * score_density + 0.25 * score_per_resident +
                         0.25 * score_weekday + 0.25 * score_modes,
    index_rank         = rank(-index_equal, ties.method = "min"),
    index_percentile   = round(100 * (n() - index_rank) / (n() - 1), 1),
    index_tier         = case_when(
      index_rank <= 12 ~ "Higher third (Rank 1-12)",
      index_rank <= 23 ~ "Middle third (Rank 13-23)",
      TRUE             ~ "Lower third (Rank 24-35)"
    ),
    index_tier = factor(index_tier, levels = c("Higher third (Rank 1-12)", "Middle third (Rank 13-23)", "Lower third (Rank 24-35)"))
  )

# Neighbour context using clean_adjacent (filtered to neighbours within the 35-LGA set)
adj_35 <- clean_adjacent %>%
  filter(lga_code21 %in% lga_35$lga_code21) %>%
  left_join(
    ta3_core %>% select(lga_code_adj = lga_code21, adj_index = index_equal, adj_rank = index_rank),
    by = "lga_code_adj"
  )

neighbour_ctx <- adj_35 %>%
  group_by(lga_code21) %>%
  summarise(
    n_neighbours_total   = n(),
    n_neighbours_in_set  = sum(!is.na(adj_index)),
    neighbours_in_set    = paste(sort(lga_name_adj[!is.na(adj_index)]), collapse = ", "),
    neighbours_mean_index = if_else(n_neighbours_in_set > 0, mean(adj_index, na.rm = TRUE), NA_real_),
    .groups = "drop"
  )

ta3_lga_index <- ta3_core %>%
  left_join(neighbour_ctx, by = "lga_code21") %>%
  mutate(
    diff_vs_neighbours = index_equal - neighbours_mean_index,
    data_flags = case_when(
      partial_boundary & low_freq_coverage ~ "Partial boundary; Low freq coverage (<85%)",
      partial_boundary                     ~ "Partial boundary",
      low_freq_coverage                    ~ "Low freq coverage (<85%)",
      !details_available                   ~ "Facility context unavailable",
      lga_name21 == "Darebin"              ~ "Higher-ed outlier set to NA",
      TRUE                                 ~ "None"
    )
  ) %>%
  arrange(index_rank, desc(index_equal))

# Sensitivity test across 5 alternative weightings + default equal weight
weight_scenarios <- tibble::tribble(
  ~scenario_id, ~scenario_name,                      ~w_density, ~w_resident, ~w_weekday, ~w_modes,
  "S0",         "Equal weights (25/25/25/25)",        0.25,       0.25,        0.25,       0.25,
  "S1",         "Density-focused (50/20/20/10)",      0.50,       0.20,        0.20,       0.10,
  "S2",         "Per-resident focused (15/50/25/10)", 0.15,       0.50,        0.25,       0.10,
  "S3",         "Service-frequency focused (15/15/55/15)", 0.15,  0.15,        0.55,       0.15,
  "S4",         "Mode-variety focused (15/15/20/50)", 0.15,       0.15,        0.20,       0.50,
  "S5",         "No mode variety (35/30/35/0)",       0.35,       0.30,        0.35,       0.00
)

sens_long <- bind_rows(lapply(seq_len(nrow(weight_scenarios)), function(i) {
  ws <- weight_scenarios[i, ]
  ta3_lga_index %>%
    transmute(
      scenario_id   = ws$scenario_id,
      scenario_name = ws$scenario_name,
      lga_code21,
      lga_name21,
      dominant_sector,
      index_score   = ws$w_density * score_density +
                      ws$w_resident * score_per_resident +
                      ws$w_weekday * score_weekday +
                      ws$w_modes * score_modes,
      rank          = rank(-index_score, ties.method = "min")
    )
}))

ta3_sensitivity <- sens_long %>%
  group_by(lga_code21, lga_name21, dominant_sector) %>%
  summarise(
    equal_rank     = rank[scenario_id == "S0"],
    equal_index    = round(index_score[scenario_id == "S0"], 1),
    min_rank       = min(rank),
    max_rank       = max(rank),
    rank_range     = max_rank - min_rank,
    mean_rank      = round(mean(rank), 1),
    .groups        = "drop"
  ) %>%
  left_join(
    sens_long %>%
      select(lga_code21, scenario_id, rank) %>%
      pivot_wider(names_from = scenario_id, values_from = rank, names_prefix = "rank_"),
    by = "lga_code21"
  ) %>%
  arrange(equal_rank)

# Spearman rank correlation of each alternative scenario with Equal weights
eq_vec <- sens_long %>% filter(scenario_id == "S0") %>% arrange(lga_code21) %>% pull(rank)
ta3_sensitivity_summary <- bind_rows(lapply(seq_len(nrow(weight_scenarios)), function(i) {
  ws <- weight_scenarios[i, ]
  v <- sens_long %>% filter(scenario_id == ws$scenario_id) %>% arrange(lga_code21) %>% pull(rank)
  top3 <- sens_long %>% filter(scenario_id == ws$scenario_id) %>% arrange(rank) %>% slice(1:3) %>% pull(lga_name21)
  bot3 <- sens_long %>% filter(scenario_id == ws$scenario_id) %>% arrange(desc(rank)) %>% slice(1:3) %>% pull(lga_name21)
  tibble::tibble(
    scenario_id   = ws$scenario_id,
    scenario_name = ws$scenario_name,
    spearman_rho  = round(cor(eq_vec, v, method = "spearman"), 3),
    max_rank_move = max(abs(eq_vec - v)),
    top_3         = paste(top3, collapse = ", "),
    bottom_3      = paste(bot3, collapse = ", ")
  )
}))

cat("TA3 Top 10 (Equal weights):\n")
print(ta3_lga_index %>% select(index_rank, lga_name21, dominant_sector, index_equal, score_density, score_per_resident, score_weekday, score_modes) %>% head(10))

cat("\nTA3 Bottom 5 (Equal weights):\n")
print(ta3_lga_index %>% select(index_rank, lga_name21, dominant_sector, index_equal, data_flags) %>% tail(5))

cat("\nTA3 Sensitivity Summary:\n")
print(ta3_sensitivity_summary)

# Save all Task 2A outputs
saveRDS(ta1_lga_scale,           file.path(OUT_DIR, "ta1_lga_scale.rds"))
saveRDS(ta1_stops_by_mode_long,  file.path(OUT_DIR, "ta1_stops_by_mode_long.rds"))
saveRDS(ta1_routes_by_mode_long, file.path(OUT_DIR, "ta1_routes_by_mode_long.rds"))
saveRDS(ta1_stops_map,           file.path(OUT_DIR, "ta1_stops_map.rds"))
saveRDS(ta2_lga_fair,            file.path(OUT_DIR, "ta2_lga_fair.rds"))
saveRDS(ta3_lga_index,           file.path(OUT_DIR, "ta3_lga_index.rds"))
saveRDS(ta3_sensitivity,         file.path(OUT_DIR, "ta3_sensitivity.rds"))
saveRDS(ta3_sensitivity_summary, file.path(OUT_DIR, "ta3_sensitivity_summary.rds"))
saveRDS(weight_scenarios,        file.path(OUT_DIR, "ta3_weight_scenarios.rds"))

write_csv(ta1_lga_scale,           file.path(OUT_DIR, "ta1_lga_scale.csv"))
write_csv(ta2_lga_fair,            file.path(OUT_DIR, "ta2_lga_fair.csv"))
write_csv(ta3_lga_index,           file.path(OUT_DIR, "ta3_lga_index.csv"))
write_csv(ta3_sensitivity,         file.path(OUT_DIR, "ta3_sensitivity.csv"))
write_csv(ta3_sensitivity_summary, file.path(OUT_DIR, "ta3_sensitivity_summary.csv"))

cat("\n=== Task 2A Data Processing complete! ===\n")
