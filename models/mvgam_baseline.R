fit_mvgam_baseline <- function(train_data, test_data, config) {
  cat("  Fitting baseline model...\n")
  
  model_family <- if (is.null(config$family) || is.na(config$family)) {
    negbinomial()  
  } else if (config$family == "poisson") {
    poisson()
  } else if (config$family == "nb") {
    negbinomial()
  } else if (config$family == "gaussian") {
    gaussian()
  } else {
    negbinomial()
  }
  
  n_series <- length(unique(as.character(train_data$series)))
  
  # After computing n_series, add this:
  level <- attr(train_data, "spatial_level") %||% "unknown"
  cat(glue::glue("    Spatial level: {level}\n"))
  cat(glue::glue("    Series: {paste(sort(unique(as.character(train_data$series))), collapse = ', ')}\n"))
  
  
  #this is doing it by subregions - need to check that it's not affecting the individual birds. 
  observation_formula <- if (n_series > 1L) {
    count ~ -1 + series
  } else {
    count ~ 1
  }
  
  cat(
    "    Using formula:",
    paste(deparse(observation_formula), collapse = " "),
    "\n"
  )
  cat("    Series levels:", paste(unique(as.character(train_data$series)), collapse = ", "), "\n")
  cat(glue::glue("    N series: {n_series}\n"))
  # saveRDS(train_data, file = glue::glue("debug_train_{unique(train_data$series)[1]}.rds"))
  # saveRDS(test_data,  file = glue::glue("debug_test_{unique(train_data$series)[1]}.rds"))
  # saveRDS(config, file = "debug_config.rds")
  
  
  tryCatch({
    model <- mvgam(
      formula  = observation_formula,
      data     = train_data,
      #newdata  = test_data,
      family   = model_family,
      silent   = 2,
      control  = list(adapt_delta = 0.99, max_treedepth = 12),
      chains = config$chains,
      warmup = config$burnin,
      iter = config$burnin + config$samples
    )

    fc   <- forecast(model, newdata = test_data, type = "response")   
    crps <- extract_crps_mvgam(fc, model_name = "baseline")

    return(list(fc = fc, crps = crps))

  }, error = function(e) {
    cat("  ✗ Baseline model failed\n")
    cat(glue::glue("    Error: {e$message}\n"))
    warning("Baseline model failed: ", e$message)
    return(NULL)
  })
}




# type
# 
# When this has the value link (default) the linear predictor is calculated on the 
# link scale. If expected is used, predictions reflect the expectation of the response 
# (the mean) but ignore uncertainty in the observation process. When response is used, 
# the predictions take uncertainty in the observation process into account to return 
# predictions on the outcome scale. When variance is used, the variance of the response 
# with respect to the mean (mean-variance relationship) is returned. When type = "terms", 
# each component of the linear predictor is returned separately in the form of a list 
# (possibly with standard errors, if summary = TRUE): this includes parametric model 
# components, followed by each smooth component, but excludes any offset and any intercept. 
# Two special cases are also allowed: type latent_N will return the estimated latent 
# abundances from an N-mixture distribution, while type detection will return the 
# estimated detection probability from an N-mixture distribution
