# Vladimir Guerrero Jr. — Plate Approach Analysis

> *He takes 74% of first pitches. Including ones right down the middle. This is why.*

**[→ View the live visualization](https://scherrology-sys.github.io/vlad-plate-approach/)**

---

## What this is

An interactive Statcast analysis of Vladimir Guerrero Jr.'s plate approach, built from real pitch-level coordinate data (5,192 pitches, 2024–2026). Five tabs of heat maps and dot plots showing where he takes, where he swings, what pitchers do to him when they get ahead, and how his approach differs by pitch type.

## Key findings

- **74.4% first-pitch take rate** — including 452 called strikes absorbed deliberately
- **He's a location-chaser on fastballs** — 12-point swing rate gap between inner and outer half
- **He's a pitch-chaser on breaking balls** — outer half swing rate nearly identical to inner half (the exploit)
- **1-2 is his most dangerous count** — 39.4% K rate, higher than 0-2
- **Taking first pitch doesn't increase his K risk** — 14% K rate in those ABs matches his overall 13.7%

## Files

| File | Description |
|------|-------------|
| `index.html` | Interactive visualization — 5 tabs, heat maps, dot plots |
| `vlad_plate_approach.R` | R code used to process and export the Statcast data |
| `Vladdy.xlsx` | Raw Baseball Savant export (batter ID: 665489) |

## How to reproduce

1. Open `vlad_plate_approach.R` in RStudio
2. Ensure `Vladdy.xlsx` is in the same directory
3. Run the script — it outputs two JSON files consumed by the HTML visualization
4. To update with fresh data, re-download from [Baseball Savant](https://baseballsavant.mlb.com/statcast_search) and re-run

**Dependencies:** `readxl`, `dplyr`, `jsonlite`, `tidyr`

## Data source

Downloaded from [Baseball Savant](https://baseballsavant.mlb.com/statcast_search)
Filters: Batter = Vladimir Guerrero Jr. (ID: 665489) · Seasons = 2024, 2025 · Regular season

## Built with

R · JavaScript · HTML/CSS · Baseball Savant Statcast

---

*Analysis by Evan Scherr · [GitHub](https://github.com/scherrology-sys)*
