# =============================================================================
# Vladimir Guerrero Jr. — Plate Approach Analysis
# Statcast pitch-level data, 2024–2026
#
# Author: Evan Scherr
# Data:   Baseball Savant (baseballsavant.mlb.com/statcast_search)
#         Export: batter = Vladimir Guerrero Jr. (ID: 665489)
#         Seasons: 2024, 2025, 2026 (partial)
#         Game type: Regular season
#
# Output: JSON coordinate files consumed by vlad_plate_approach.html
#         Summary statistics tables
#
# Dependencies: readxl, dplyr, jsonlite, tidyr
# =============================================================================

library(readxl)
library(dplyr)
library(jsonlite)
library(tidyr)

# =============================================================================
# 1. LOAD DATA
# =============================================================================

# Baseball Savant CSV export saved as xlsx
# Download from: baseballsavant.mlb.com/statcast_search
# Filters: Batter = Guerrero Jr., Vladimir | Season = 2024, 2025 | Type = Regular Season

df <- read_excel("Vladdy.xlsx")

cat("Rows loaded:", nrow(df), "\n")
cat("Date range:", format(min(df$game_date)), "to", format(max(df$game_date)), "\n")
cat("Seasons:", paste(sort(unique(df$game_year)), collapse = ", "), "\n")


# =============================================================================
# 2. CLASSIFY PITCH OUTCOMES
# =============================================================================

swing_types <- c("swinging_strike", "foul", "foul_tip",
                 "hit_into_play", "swinging_strike_blocked")

take_types  <- c("ball", "called_strike", "blocked_ball", "automatic_ball")

pitch_families <- c(
  "4-Seam Fastball" = "Fastball",
  "Sinker"          = "Fastball",
  "Cutter"          = "Fastball",
  "Slider"          = "Breaking",
  "Sweeper"         = "Breaking",
  "Curveball"       = "Breaking",
  "Knuckle Curve"   = "Breaking",
  "Slurve"          = "Breaking",
  "Changeup"        = "Offspeed",
  "Split-Finger"    = "Offspeed"
)

df <- df |>
  mutate(
    is_swing      = description %in% swing_types,
    is_take       = description %in% take_types,
    pitch_family  = recode(pitch_name, !!!pitch_families, .default = "Other"),

    # Strict out-of-zone definition using batter-specific sz_top / sz_bot
    out_of_zone   = (abs(plate_x) > 0.831) |
                    (plate_z < sz_bot)      |
                    (plate_z > sz_top)
  )


# =============================================================================
# 3. SUMMARY STATISTICS
# =============================================================================

# --- 3a. First-pitch behaviour ---
first_pitches <- df |> filter(balls == 0, strikes == 0)

fp_summary <- first_pitches |>
  summarise(
    total_fp         = n(),
    fp_swings        = sum(is_swing),
    fp_takes         = sum(is_take),
    fp_swing_pct     = round(mean(is_swing) * 100, 1),
    fp_called_strike = sum(description == "called_strike"),
    fp_cs_pct        = round(fp_called_strike / total_fp * 100, 1),
    fp_ball_pct      = round(sum(description == "ball") / total_fp * 100, 1)
  )

cat("\n--- First Pitch Summary ---\n")
print(fp_summary)


# --- 3b. Overall plate discipline ---
discipline <- df |>
  summarise(
    total_pitches   = n(),
    swing_pct       = round(mean(is_swing) * 100, 1),
    chase_pct       = round(mean(is_swing[out_of_zone], na.rm = TRUE) * 100, 1),
    zone_swing_pct  = round(mean(is_swing[!out_of_zone], na.rm = TRUE) * 100, 1),
    whiff_pct       = round(
      sum(description %in% c("swinging_strike", "swinging_strike_blocked")) /
      sum(is_swing) * 100, 1),
    avg_ev          = round(mean(launch_speed, na.rm = TRUE), 1)
  )

cat("\n--- Overall Plate Discipline ---\n")
print(discipline)


# --- 3c. Two-strike count analysis ---
two_strike_counts <- df |>
  filter(strikes == 2) |>
  group_by(balls, strikes) |>
  summarise(
    n          = n(),
    k_rate     = round(sum(events == "strikeout", na.rm = TRUE) /
                       sum(!is.na(events)) * 100, 1),
    bb_rate    = round(sum(events == "walk", na.rm = TRUE) /
                       sum(!is.na(events)) * 100, 1),
    .groups    = "drop"
  ) |>
  mutate(count = paste0(balls, "-", strikes)) |>
  select(count, n, k_rate, bb_rate)

cat("\n--- Two-Strike Counts ---\n")
print(two_strike_counts)


# --- 3d. Swing rate by pitch family and zone location ---
location_analysis <- df |>
  filter(!is.na(plate_x)) |>
  mutate(
    zone_half = case_when(
      plate_x < -0.1  ~ "Inner",
      plate_x >  0.1  ~ "Outer",
      TRUE             ~ "Middle"
    )
  ) |>
  filter(pitch_family != "Other") |>
  group_by(pitch_family, zone_half) |>
  summarise(
    n          = n(),
    swing_pct  = round(mean(is_swing) * 100, 1),
    .groups    = "drop"
  ) |>
  filter(n > 15) |>
  pivot_wider(names_from = zone_half, values_from = c(n, swing_pct))

cat("\n--- Swing Rate by Pitch Family × Location ---\n")
print(location_analysis)


# --- 3e. Whiff rates and exit velocity by pitch type ---
pitch_type_summary <- df |>
  filter(!is.na(pitch_name)) |>
  group_by(pitch_name, pitch_family) |>
  summarise(
    n              = n(),
    fp_swing_pct   = round(
      sum(is_swing[balls == 0 & strikes == 0]) /
      sum(balls == 0 & strikes == 0) * 100, 1),
    all_swing_pct  = round(mean(is_swing) * 100, 1),
    whiff_pct      = round(
      sum(description %in% c("swinging_strike", "swinging_strike_blocked")) /
      sum(is_swing) * 100, 1),
    avg_ev         = round(mean(launch_speed[is_swing], na.rm = TRUE), 1),
    .groups        = "drop"
  ) |>
  filter(n >= 50) |>
  arrange(desc(n))

cat("\n--- Pitch Type Breakdown ---\n")
print(pitch_type_summary)


# --- 3f. AB outcomes after first-pitch take ---
fp_take_ab_nums <- df |>
  filter(balls == 0, strikes == 0, is_take) |>
  pull(at_bat_number) |>
  unique()

ab_outcomes_after_take <- df |>
  filter(at_bat_number %in% fp_take_ab_nums, !is.na(events)) |>
  distinct(at_bat_number, .keep_all = TRUE) |>
  count(events, sort = TRUE) |>
  mutate(pct = round(n / sum(n) * 100, 1))

cat("\n--- AB Outcomes After First-Pitch Take ---\n")
print(ab_outcomes_after_take)


# =============================================================================
# 4. BUILD COORDINATE DATASETS FOR VISUALIZATION
# =============================================================================

# Helper: extract plate_x / plate_z as named lists, dropping NAs
coords <- function(subdf) {
  clean <- subdf |> filter(!is.na(plate_x), !is.na(plate_z))
  list(
    x = round(clean$plate_x, 4),
    z = round(clean$plate_z, 4)
  )
}

# Strike zone averages (used to draw zone box in JS)
sz_top_avg <- round(mean(df$sz_top, na.rm = TRUE), 4)
sz_bot_avg <- round(mean(df$sz_bot, na.rm = TRUE), 4)

# --- Dataset 1: First-pitch takes ---
fp_takes  <- df |> filter(balls == 0, strikes == 0, is_take)

# --- Dataset 2: First-pitch swings ---
fp_swings <- df |> filter(balls == 0, strikes == 0, is_swing)

# --- Dataset 3: All two-strike counts ---
behind    <- df |> filter(strikes == 2)

# --- Dataset 4: Subsequent pitches after a first-pitch take ---
subsequent <- df |>
  filter(at_bat_number %in% fp_take_ab_nums, pitch_number > 1)

# --- Dataset 5: Pitch family breakdown (swings vs takes) ---
zone_by_family <- lapply(c("Fastball", "Breaking", "Offspeed"), function(fam) {
  sub <- df |> filter(pitch_family == fam, !is.na(plate_x), !is.na(plate_z))
  list(
    x  = round(sub$plate_x, 4),
    z  = round(sub$plate_z, 4),
    sw = as.integer(sub$is_swing)
  )
}) |> setNames(c("Fastball", "Breaking", "Offspeed"))


# =============================================================================
# 5. EXPORT JSON
# =============================================================================

# Main coordinate file (tabs 1–4)
main_export <- list(
  sz_top     = sz_top_avg,
  sz_bot     = sz_bot_avg,
  takes      = coords(fp_takes),
  swings     = coords(fp_swings),
  behind     = coords(behind),
  revisited  = coords(subsequent),
  count_stats = list(
    `02` = list(
      n      = nrow(behind |> filter(balls == 0)),
      k_pct  = two_strike_counts$k_rate[two_strike_counts$count == "0-2"],
      bb_pct = two_strike_counts$bb_rate[two_strike_counts$count == "0-2"]
    ),
    `12` = list(
      n      = nrow(behind |> filter(balls == 1)),
      k_pct  = two_strike_counts$k_rate[two_strike_counts$count == "1-2"],
      bb_pct = two_strike_counts$bb_rate[two_strike_counts$count == "1-2"]
    ),
    `22` = list(
      n      = nrow(behind |> filter(balls == 2)),
      k_pct  = two_strike_counts$k_rate[two_strike_counts$count == "2-2"],
      bb_pct = two_strike_counts$bb_rate[two_strike_counts$count == "2-2"]
    ),
    `32` = list(
      n      = nrow(behind |> filter(balls == 3)),
      k_pct  = two_strike_counts$k_rate[two_strike_counts$count == "3-2"],
      bb_pct = two_strike_counts$bb_rate[two_strike_counts$count == "3-2"]
    )
  )
)

write(toJSON(main_export, auto_unbox = TRUE, digits = 4),
      "vlad_compact2.json")

# Pitch family file (tab 5)
pitch_export <- list(
  zone_data  = zone_by_family,
  table      = pitch_type_summary |>
    select(name = pitch_name, n, fp_swing = fp_swing_pct,
           all_swing = all_swing_pct, whiff = whiff_pct, avg_ev) |>
    as.list() |>
    (\(x) lapply(seq_len(nrow(pitch_type_summary)), function(i)
      lapply(x, `[[`, i)))(),
  loc_table  = location_analysis
)

write(toJSON(pitch_export, auto_unbox = TRUE, digits = 4),
      "vlad_pitch_tab.json")

cat("\n✓ JSON files written: vlad_compact2.json, vlad_pitch_tab.json\n")
cat("  Feed these into vlad_plate_approach.html\n")


# =============================================================================
# 6. REPRODUCIBILITY NOTE
# =============================================================================
#
# To update this analysis for a new season:
#   1. Go to baseballsavant.mlb.com/statcast_search
#   2. Filter: Batter = Guerrero Jr., Vladimir | Game type = Regular season
#   3. Add the new season year
#   4. Export CSV, save as Vladdy.xlsx (or update the read_excel() path)
#   5. Re-run this script
#   6. Replace the JSON files alongside the HTML visualization
#
# The HTML file reads the JSON at runtime — no other changes needed.
#
# Session info:
cat("\n--- Session Info ---\n")
sessionInfo()
