```markdown
# Wading Bird Population Forecasting

A comparative forecasting framework for Everglades wading bird populations using dynamic Generalized Additive Models (mvgam) and traditional time series models (fable), with sliding-window cross-validation and multi-scale spatial comparisons.

---

## Overview

The pipeline evaluates forecast skill across species, spatial scales, and model families using three metrics:

- **CRPS** — Continuous Ranked Probability Score (full predictive distribution accuracy)
- **RMSE** — Root Mean Squared Error (point-forecast accuracy)
- **RPS** — Ranked Probability Score (ordinal categorical accuracy)

All results are saved to disk window-by-window to control memory use. Skill scores are computed relative to a baseline model and lower-tail winsorized at −1 for visualization.

---

## Installation

```r
install.packages(c(
  "config", "conflicted", "digest", "distributional",
  "dplyr", "fable", "fabletools", "feasts",
  "future", "ggExtra", "ggplot2",
  "patchwork", "pdftools", "qpdf",
  "readr", "remotes", "sf", "terra",
  "tibble", "tidyr", "tsibble", "yaml", "zoo"
))

remotes::install_github("nicholasjclark/mvgam")     # Dynamic GAMs (v2.0+)
remotes::install_github("weecology/wader")           # Wading bird census
remotes::install_github("weecology/edenR")           # EDEN water covariates
remotes::install_github("hendersontrent/fable.gam")  # Fable GAM extension
```

---

## Directory Structure

```text
.
├── config.yml                        # All configuration profiles
├── utils.R                           # Shared helpers, disk I/O, guards
├── data.R                            # EDEN water, PRISM temperature, bird data
├── fit.R                             # mvgam data prep, CRPS/RMSE/RPS scoring
├── evaluate.R                        # Sliding-window cross-validation
├── report.R                          # Skill plots, PDFs, scale comparisons
├── pipeline.R                        # Orchestration and run_all_scales()
├── models/
│   ├── mvgam_baseline.R              # Long-term series intercept
│   ├── mvgam_ar.R                    # AR(1) latent process
│   ├── mvgam_ar_exog.R               # AR(1) + linear water covariates
│   ├── mvgam_ar_exog_plus.R          # AR(1) + t2() tensor interaction
│   ├── mvgam_species_specific.R      # Shared smooths + per-species fs deviations
│   ├── mvgam_trait.R                 # Trait-informed covariate smooths
│   ├── mvgam_trait2.R                # Traits + guilds + allometric scaling
│   └── fable_models.R                # ARIMA, TSLM, ARIMA-exog, GAM
├── cache/                            # Hashed data caches (auto-generated)
├── WaterData/                        # Cached EDEN covariate CSVs
├── PrismData/                        # Downloaded PRISM daily rasters
└── results/                          # Pipeline output (auto-generated)
```

---

## Species Options

Configured via `config.yml` or the `species` argument of `run_all_scales()`:

| Value | Description |
|---|---|
| `"top6"` | Great Blue Heron, Great Egret, Roseate Spoonbill, Snowy Egret, White Ibis, Wood Stork |
| `"all"` | All species in the database |
| `c("wost", "whib")` | Custom species list |
| `"total"` | Aggregate selected species into a single `"Total"` series |

---

**Top 6 (default)**

| Code | Common Name |
|---|---|
| `gbhe` | Great Blue Heron |
| `greg` | Great Egret |
| `rosp` | Roseate Spoonbill |
| `sneg` | Snowy Egret |
| `whib` | White Ibis |
| `wost` | Wood Stork |

**Additional species (available with `include_species: "all"`)**

| Code | Common Name |
|---|---|
| `anhi` | Anhinga |
| `lada` | Large Dark Ardeid (generic) |
| `lawh` | Large White Ardeid (generic) |
| `limp` | Limpkin |
| `smda` | Small Dark Ardeid (generic) |
| `smhe` | Small Heron (generic) |
| `smwh` | Small White Ardeid (generic) |
| `trhe` | Tricolored Heron |
| `unkn` | Unknown species |

The generic codes (`lada`, `lawh`, `smda`, `smhe`, `smwh`, `unkn`) are excluded by default even when using `include_species: "all"`, unless `include_unknowns: true` is also set.

---

## Spatial Levels

| Level | Description | Water join |
|---|---|---|
| `system` | One series per species, Everglades-wide | `region == "all"` |
| `subregion` | One series per species × subregion | Per-subregion |
| `colony` | One series per species × colony | Via subregion |

> Regions `bigcypress` and `coastal` are excluded by default because they lack water covariate coverage.

---

## Quick Start

### Single scale run

```r
source("pipeline.R")

# Run the testing profile (baseline + AR, 3 windows, system scale)
run_forecasting_pipeline(profile = "testing")

# Run a specific scale
run_single_scale("subregion", profile = "test_subregion")
```

### Multi-scale comparison run

```r
source("pipeline.R")

result <- run_all_scales(
  profile         = "run_all_scales_test",
  scales          = c("system", "subregion"),
  species         = "top6",
  models          = c("mvgam"),
  mvgam_models    = c("baseline", "ar", "ar_exog"),
  exclude_ordinal = FALSE,
  mvgam_family    = "nb",
  windows         = NA,           # all available
  horizon         = 2L,
  exclude_regions = c("bigcypress", "coastal")
)
```

Both scale runs are saved inside a single timestamped parent directory:

```text
results/scale_comparison_system-subregion_top6_baseline_ar_ar_exog_0w_2h_<timestamp>/
  ├── master_config.rds
  ├── scale_run_manifest.csv
  ├── system_top6_baseline_ar_ar_exog_0w_2h_<timestamp>/     ← system run
  ├── subregion_top6_baseline_ar_ar_exog_0w_2h_<timestamp>/  ← subregion run
  └── comparison/                                             ← cross-scale figures
```

### Replot without refitting

```r
source("report.R")

# Replot skill figures from a saved run
run_dir <- "results/system_top6_baseline_ar_3w_2h_<timestamp>"
saved   <- readRDS(file.path(run_dir, "forecast_results.rds"))
plot_framework_skills(saved$mvgam$metrics, "mvgam", run_dir)

# Generate scale comparison figures from two completed runs
compare_scales(
  run_dirs = c(
    system    = "results/system_top6_...",
    subregion = "results/subregion_top6_..."
  ),
  output_dir = "results/my_comparison"
)
```

---

## Evaluation Metrics

### CRPS
Scores the full predictive distribution against the observation.  
Lower = Better. Computed by `mvgam::score()` for mvgam and `fabletools::accuracy()` for fable.

### RMSE
Point-forecast accuracy:

```
RMSE = sqrt(mean((Estimate − count)²))
```

- **mvgam**: uses predictive median (`predQ50`)
- **fable**: uses predictive mean (`.mean`)

Lower = Better.

### RPS (Ordinal)
Scores cumulative category probabilities:

1. Training-data quantiles (default: 33%, 50%, 67%) define four bins.
2. Forecast distribution is converted to cumulative bin probabilities.
3. Score penalizes probability mass assigned to wrong bins.

Lower = Better.  
- **mvgam**: normal approximation using the 95% CI width  
- **fable**: exact CDF from the `distributional` object

### Skill Scores & Lower-Tail Winsorizing

```
skill = 1 − (model_metric / baseline_metric)

> 0  : outperforms baseline
= 0  : equal to baseline
< 0  : underperforms baseline (floored at −1 for plots)
```

Skill scores below −1 are **lower-tail winsorized** (`pmax(skill, -1)`) for visualization.  
Raw unclipped values are always saved to CSV.

---

## Configuration

All settings are controlled by `config.yml` using the `config` R package. Every profile inherits from `default`.

```yaml
default:
  spatial:
    level: system           # "system" | "subregion" | "colony"
    include_species: "top6" # "top6" | "all" | ["wost", "whib"]
    forecast_totals: false  # collapse species into "Total"
    exclude_regions: []
    min_years_required: 10

  models:
    mvgam: [baseline, ar, ar_exog, ar_exog_plus, species_specific, trait, trait2]
    fable: [baseline, arima, tslm, arima_exog, gam]

  run_mvgam: false
  run_fable: true

  family: "nb"              # "nb" | "gaussian"
  chains: 4
  burnin: 2000
  samples: 2000
  adapt_delta: 0.95
  max_treedepth: 10

  train_years: 20
  test_years: 2
  cv_windows: null           # null = all available windows

  use_ordinal: true
  ordinal_breaks: [0.33, 0.50, 0.67]
  sliding_window_breaks: true

  cache:
    data: true
    models: false
```

### Key profiles

| Profile | Purpose |
|---|---|
| `quick_test` | 1 chain, 1 window, baseline only — fastest smoke test |
| `testing` | 2 chains, 3 windows, baseline + AR |
| `test_subregion` | As `testing` but subregion level, `adapt_delta: 0.99` |
| `run_all_scales_test` | 2 windows, 2 models — multi-scale smoke test |
| `production` | Full run, all models, all windows |
| `production_subregion` | As `production` but subregion level |

> **Note on profile inheritance:** `config::get()` does a **shallow merge** of nested sub-lists. If a profile overrides `spatial:`, the entire `spatial` block must be repeated — only overriding individual keys is not supported.

---

## Outputs

### Single-scale run directory

```text
results/<scale>_<species>_<models>_<windows>w_<horizon>h_<timestamp>/
  ├── config.rds
  ├── data.rds
  ├── forecast_results.rds               # predictions + metrics + window records
  ├── metrics_only.rds                   # lightweight metrics for comparisons
  ├── all_models_forecasts.pdf           # combined forecast PDF
  ├── forecast_pdf_manifest.csv
  ├── mvgam_crps_skill_over_time.png
  ├── mvgam_rmse_skill_over_time.png
  ├── mvgam_rps_skill_over_time.png
  ├── mvgam_all_skills_over_time.png
  ├── mvgam_best_model_counts.png
  └── windows/
      └── system_<test_year>/
          ├── train_data.rds
          ├── test_data.rds
          └── mvgam/
              ├── metadata.rds
              ├── predictions.rds
              ├── metrics.rds
              └── <model>/
                  ├── forecast.rds
                  └── plots/             # native PNG plots (optional)
```

### Multi-scale comparison directory

```text
results/scale_comparison_<scales>_<species>_<models>_<timestamp>/
  ├── master_config.rds
  ├── scale_run_manifest.csv
  ├── <system run>/
  ├── <subregion run>/
  └── comparison/
      ├── all_models_summary.csv
      ├── window_skill_all_scales.csv    # raw unclipped skill scores
      ├── window_skill_scale_means.csv
      ├── all_models_window_delta.csv
      ├── all_models_window_delta.png    # system − subregion timeseries
      ├── all_models_delta_density.png
      ├── all_models_delta_ecdf.png
      ├── all_models_delta_violin.png
      └── <model>/
          ├── window_skill_by_scale.png
          ├── window_delta_skill.png
          ├── window_delta_skill.csv
          └── window_delta_<entity>_<metric>.png   # marginal density
```

---

## Temperature Data (PRISM)

Daily mean, minimum, and maximum temperatures are downloaded from PRISM and extracted as polygon means over EDEN boundaries. Temperature data is stored as a **separate daily table** (`date`, `region`, `tmean_c`, `tmin_c`, `tmax_c`) and is not yet joined to the annual bird/water model inputs.

```r
source("data.R")

# Download and extract daily temperature (caches by month)
daily_temp <- get_daily_temperature(
  start_date = "1993-01-01",
  end_date   = "2025-12-31"
)
```

Before using temperature as a forecast covariate, define a time-period summary (e.g., breeding season, water year) to avoid future-data leakage.

---

## Running on HiPerGator

### Setup (login node)

```bash
source setup_env.sh
Rscript install_packages.R
```

### Interactive compute session

```bash
srundev --time 4:00:00 --mem 32gb --cpus-per-task 4
```

### Execute (compute node)

```bash
source setup_env.sh
Rscript -e "source('pipeline.R'); run_all_scales(profile = 'run_all_scales_production')"
```

Results are automatically zipped and the original folder removed when running on HiPerGator (`/blue/ewhite` is detected automatically).

---

## Troubleshooting

### Forecast PDF pages are blank
`mvgam::plot()` returns a ggplot/patchwork object in v2.0+ rather than drawing directly to the device. The pipeline captures and `print()`s the returned object. Confirm you are using the current `report.R`.

### AR model fails at subregion with missing water covariates
`bigcypress` and `coastal` have no water coverage. Always include `exclude_regions: ["bigcypress", "coastal"]` in any profile that uses the subregion level.

### Profile spatial block not being applied
`config::get()` performs a shallow merge of nested sub-lists. If a profile overrides `spatial:`, repeat the full `spatial` block — partial overrides silently lose inherited fields.

### Severe divergences at subregion scale
Joint models over 60+ series need `adapt_delta: 0.99` and `max_treedepth: 12` or higher. Use the `test_subregion` profile as a starting point, or set `run_by_region: true` to fit one model per region.

### Out-of-memory termination
Raw forecast objects are saved to disk and released between models and windows. If memory is still exhausted, reduce `chains` or run models individually rather than jointly.

### Stale data cache
If water or bird source data is refreshed, delete the affected `cache/data_*.rds` files before the next run. The cache key is a hash of the spatial configuration, so changing `exclude_regions` or `include_species` automatically invalidates the cache.
```