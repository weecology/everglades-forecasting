# =============================================================================
# install_packages.R
# Install project R packages into the personal HiPerGator library on /blue.
#
# Before running:
#   1. Load the R and spatial-library modules used by the project.
#   2. Run with that same R version/environment when running the pipeline.
#
# Run:
#   Rscript install_packages.R
# =============================================================================

# Default to user's library under R_LIBS_USER or current user's /blue space
lib_path <- Sys.getenv("R_LIBS_USER", unset = "/blue/ewhite/alexanderblochel/R/libs")

if (!dir.exists("/blue")) {
  stop("This installer is intended for HiPerGator: /blue was not found.")
}
if (!dir.create(lib_path, recursive = TRUE, showWarnings = FALSE) &&
    !dir.exists(lib_path)) {
  stop("Could not create R library directory: ", lib_path)
}
if (file.access(lib_path, 2) != 0) {
  stop("R library directory is not writable: ", lib_path)
}

.libPaths(c(lib_path, .libPaths()))
cat("R version: ", R.version.string, "\n", sep = "")
cat("Library:   ", normalizePath(lib_path), "\n", sep = "")
cat("Library paths:\n")
print(.libPaths())

# Remove any stale lock files that could block installation
stale_locks <- list.files(lib_path, pattern = "^00LOCK", full.names = TRUE)
if (length(stale_locks) > 0) {
  cat("\nRemoving stale lock files:\n")
  for (lock in stale_locks) {
    cat("  ", lock, "\n")
    unlink(lock, recursive = TRUE)
  }
}

# Use CRAN source packages.
cran_repo <- "https://cloud.r-project.org"
options(repos = c(CRAN = cran_repo))

# fs requires libuv; use the bundled static version on HiPerGator
Sys.setenv(USE_BUNDLED_LIBUV = 1)

# Function to handle package-specific configure args (e.g. units)
install_one_package <- function(pkg) {
  if (requireNamespace(pkg, quietly = TRUE)) {
    return(invisible(TRUE))
  }
  
  if (pkg == "units") {
    ud_dir <- Sys.getenv("HPC_UDUNITS_DIR")
    cfg_args <- character(0)
    if (nzchar(ud_dir)) {
      cfg_args <- sprintf("--with-udunits2-include=%s/include --with-udunits2-lib=%s/lib", ud_dir, ud_dir)
    }
    
    install_res <- tryCatch(
      install.packages(
        "units",
        lib = lib_path,
        repos = cran_repo,
        configure.args = cfg_args,
        dependencies = TRUE,
        Ncpus = 1
      ),
      error = function(e) e
    )
    
    # If build failed or udunits module was missing, fall back to the working build
    if (!requireNamespace("units", quietly = TRUE)) {
      fallback_src <- "/blue/ewhite/alexanderblochel/R/libs/units"
      if (dir.exists(fallback_src) && normalizePath(fallback_src) != normalizePath(lib_path)) {
        cat("Notice: Falling back to copying working 'units' installation from ", fallback_src, "\n")
        file.copy(fallback_src, lib_path, recursive = TRUE)
      }
    }
  } else {
    install.packages(pkg, lib = lib_path, repos = cran_repo, dependencies = TRUE, Ncpus = 1)
  }
}

install_packages <- function() {
  # Packages required by the `new_structure/` code base
  packages <- c(
    # Core data handling
    "digest", "dplyr", "tidyr", "readr", "tsibble", "zoo",
    "tibble",
    
    # Visualization
    "ggplot2",
    # Modeling
    "mvgam", "distributional", "fable", "fable.gam", "feasts",
    
    # Parallel / utilities
    "future", "furrr", "progressr", "glue",
    
    # Conflict handling (used via conflicted::)
    "conflicted",

    # Spatial & units (required by some models, though not directly used in new_structure)
    "units", "sf", "stars", "terra",

    # GitHub packages used elsewhere but may be needed for full functionality
    "edenR", "wader"
  )
  
  for (package in packages) {
    install_one_package(package)
  }
}

cat("\nInstalling CRAN packages into ", lib_path, "...\n", sep = "")
install_packages()

# cmdstanr is distributed through the Stan r-universe, with CRAN as a
# fallback for dependencies. This does not install CmdStan itself.
cat("\nInstalling cmdstanr...\n")
if (!requireNamespace("cmdstanr", quietly = TRUE)) {
  install.packages(
    "cmdstanr",
    lib = lib_path,
    repos = c(
      "https://stan-dev.r-universe.dev",
      CRAN = cran_repo
    ),
    dependencies = TRUE,
    Ncpus = 1
  )
}

# These GitHub packages are installed from source.
cat("\nInstalling edenR from GitHub...\n")
if (!requireNamespace("edenR", quietly = TRUE)) {
  remotes::install_github(
    "weecology/edenR",
    lib = lib_path,
    dependencies = TRUE,
    upgrade = "never"
  )
}

cat("\nInstalling wader from GitHub...\n")
if (!requireNamespace("wader", quietly = TRUE)) {
  remotes::install_github(
    "weecology/wader",
    lib = lib_path,
    dependencies = TRUE,
    upgrade = "never"
  )
}

cat("\nInstalling fable.gam from GitHub...\n")
if (!requireNamespace("fable.gam", quietly = TRUE)) {
  remotes::install_github(
    "hendersontrent/fable.gam",
    lib = lib_path,
    dependencies = TRUE,
    upgrade = "never"
  )
}

# Confirm installation and test that the key packages can be loaded.
requested_packages <- c(
  "digest", "dplyr", "tidyr", "readr", "tsibble", "zoo",
  "ggplot2", "patchwork", "stringr", "glue", "ggExtra", "ggside", "pdftools",
  "mvgam", "distributional", "verification", "fable", "feasts",
  "future", "furrr", "progressr",
  "config", "conflicted", "remotes", "fs", "devtools",
  "units", "sf", "stars", "terra",
  "cmdstanr", "edenR", "wader", "fable.gam"
)

installed <- rownames(installed.packages(lib.loc = lib_path))
missing <- setdiff(requested_packages, installed)
if (length(missing) > 0) {
  cat("\nPackages missing from ", lib_path, ":\n", sep = "")
  cat(paste0("  - ", missing, collapse = "\n"), "\n")
  stop("Some requested packages were not installed.")
}

cat("\nTesting package loads...\n")
for (pkg in requested_packages) {
  cat("  ", pkg, ": ", sep = "")
  loadNamespace(pkg, lib.loc = lib_path)
  cat("OK\n")
}

cat("\nAll requested packages are installed and load in:\n", lib_path, "\n", sep = "")
cat("Note: cmdstanr is installed, but CmdStan itself must be installed separately.\n")