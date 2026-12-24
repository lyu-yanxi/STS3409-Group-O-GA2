# STS3409-Group-O-GA2

Interactive ShinyR application and reproducible workflow for **STS3409: Computational Statistics** (Universiti Putra Malaysia), analyzing daily climate data for Dili (1960–2025, $n = 24{,}107$).

- **Live ShinyR App:** https://ainna.shinyapps.io/STS3409_SCL_2_GROUP_O/
- **Course / Instructor:** STS3409 — Dr. Ahmad Hakiim Jamaluddin
- **Submission Deadline:** 29 December 2026, 11:59 PM

## Repository Structure

```text
.
├── app.R                     # ShinyR application (UI + Server)
├── dili_daily_clean.csv      # Cleaned daily dataset (rename from dili_daily_clean (1).csv if needed)
├── data_dictionary.md        # Variable definitions, units, and derived regimes
├── cleaning_script.R         # Data cleaning & preprocessing script (add if not yet committed)
├── renv.lock                 # R package lockfile for reproducible environment
└── README.md
```

## Quick Start (Run Locally)

1. Clone this repository and open the project folder in RStudio.
2. Restore package versions from the lockfile:

```r
install.packages("renv")
renv::restore()
```

3. Ensure `dili_daily_clean.csv` is in the project root (matching `read.csv("dili_daily_clean.csv")` in `app.R`).
4. Launch the app:

```r
shiny::runApp("app.R")
```

## Data & Scope Notes

- **Coverage:** 1960-01-01 to 2025-12-31 (`tmax`, `tmin`, `prcp`, `wind`, `srad`, plus derived `season`, `decade`, and `wet_day`).
- **Source Portal:** `[CONFIRM_SOURCE_PORTAL: NASA Earthdata / World Bank HDX / ERA5 Historical]`
- **Known Implementation Notes (for transparency & Q&A):**
  - `app.R` currently uses a single-file layout (`app.R`) rather than separate `ui.R` / `server.R` files.
  - Outlier tab Mahalanobis distance currently evaluates the first two climate variables (`tmax`, `tmin`) regardless of the univariate selector.
  - Gamma (log) GLM requires strictly positive response values (`prcp > 0`); zero-rainfall days should be handled separately in extended scripts.
