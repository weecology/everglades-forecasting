# =============================================================================
# utils.R - Shared helpers for the wading bird forecasting pipeline
#
# Sourced first by all other pipeline files. No dependencies on other
# project scripts.
#
# Contents:
#   - Null-coalescing operator
#   - Numeric guards (positive_integer, finite_mean, safe_skill)
#   - Series key detection (evaluation_keys, assert_unique_rows)
#   - Disk helpers (disk_safe_name, disk_create_dir, disk_save_rds,
#                   evaluation_output_dir)
#   - Config initialisation (guard_config_init, get_pipeline_config)
# =============================================================================

library(dplyr)
library(tibble)

# -----------------------------------------------------------------------------
# NULL-COALESCING
# -----------------------------------------------------------------------------

`%||%` <- function(x, y) if (is.null(x)) y else x

# -----------------------------------------------------------------------------
# NUMERIC GUARDS
# -----------------------------------------------------------------------------

# Coerce x to a positive integer, or stop with a clear message.
positive_integer <- function(x, name) {
  if (length(x) != 1L || !is.numeric(x) ||
      !is.finite(x) || x < 1 || x != floor(x)) {
    stop(name, " must be a positive integer.")
  }
  as.integer(x)
}

# Mean that returns NA when all values are missing.
# Does NOT silently accept Inf — use is.finite() upstream if needed.
finite_mean <- function(x) {
  if (!length(x) || all(is.na(x))) return(NA_real_)
  mean(x, na.rm = TRUE)
}

# Skill score: 1 - value/baseline, NA when either is missing or baseline <= 0.
safe_skill <- function(value, baseline) {
  out   <- rep(NA_real_, length(value))
  valid <- is.finite(value) & is.finite(baseline) & baseline > 0
  out[valid] <- 1 - value[valid] / baseline[valid]
  out
}

# -----------------------------------------------------------------------------
# SERIES KEY DETECTION
# -----------------------------------------------------------------------------

# Returns the grouping keys present in df.
# Always includes "species"; adds "region" when non-NA values are present.
evaluation_keys <- function(df) {
  has_region <- "region" %in% names(df) && any(!is.na(df[["region"]]))
  c("species", if (has_region) "region")
}

# Stop if df is missing required columns or has duplicate key combinations.
assert_unique_rows <- function(df, keys, label) {
  missing <- setdiff(keys, names(df))
  if (length(missing)) {
    stop(label, " is missing columns: ", paste(missing, collapse = ", "))
  }
  if (anyDuplicated(as.data.frame(df[keys]))) {
    stop(label, " has duplicate rows for: ", paste(keys, collapse = ", "))
  }
  invisible(NULL)
}

# -----------------------------------------------------------------------------
# DISK HELPERS
# -----------------------------------------------------------------------------

# Sanitise a string for use in file/directory names.
disk_safe_name <- function(x) {
  gsub("[^A-Za-z0-9_.-]", "_", as.character(x))
}

# Create a directory (and all parents). Errors if creation fails.
disk_create_dir <- function(path) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(path)) stop("Could not create directory: ", path)
  invisible(path)
}

# Atomic write: write to a temp file then rename.
# Prevents partial reads if the process is interrupted mid-save.
disk_save_rds <- function(object, path) {
  disk_create_dir(dirname(path))
  tmp <- tempfile(pattern = ".writing_", tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)
  
  saveRDS(object, tmp, compress = TRUE)
  
  if (file.exists(path) && !file.remove(path)) {
    stop("Could not replace existing file: ", path)
  }
  if (!file.rename(tmp, path)) {
    stop("Could not finish saving: ", path)
  }
  invisible(path)
}

# Resolve the root output directory for a run.
# Looks for config$output_dir, then the global run_folder, then errors clearly.
evaluation_output_dir <- function(config) {
  path <- config$output_dir
  
  if (is.null(path) &&
      exists("run_folder", envir = .GlobalEnv, inherits = FALSE)) {
    path <- get("run_folder", envir = .GlobalEnv, inherits = FALSE)
  }
  
  if (is.null(path)) {
    stop(
      "Set CONFIG$output_dir before calling fit_sliding_window(). ",
      "pipeline.R does this automatically."
    )
  }
  
  disk_create_dir(path)
  path
}

# -----------------------------------------------------------------------------
# CONFIG INITIALISATION
# -----------------------------------------------------------------------------

# Populate the global CONFIG from config.yml if it is not already present.
# Called lazily so sourcing utils.R alone does not trigger a config read.
guard_config_init <- function() {
  if (!exists("CONFIG", inherits = TRUE)) {
    assign("CONFIG", config::get(), envir = .GlobalEnv)
  }
  invisible(NULL)
}

# Retrieve the active pipeline config, initialising from config.yml if needed.
get_pipeline_config <- function() {
  guard_config_init()
  get("CONFIG", inherits = TRUE)
}

cat("utils.R loaded\n")