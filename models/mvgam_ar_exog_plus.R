# =============================================================================
# mvgam_ar_exog_plus.R
#
# AR(1) process with a tensor product interaction between breeding-season
# depth and dry days.
#
# mvgam 2.0 changes applied (per developer feedback):
#   - bquote() wrapped in eval() so the trend_formula is a formula, not a call
#   - ti() replaced with t2() (brms cannot fit ti())
#   - AR(p = 1) added as an explicit term in the trend formula
# =============================================================================

fit_mvgam_ar_exog_plus <- function(train, test, config) {
  family <- switch(
    config$family %||% "nb",
    nb = mvgam::negbinomial(),
    gaussian = gaussian(),
    stop("Unsupported family: ", config$family)
  )
  
  k_depth <- max(4L, config$k_depth %||% 5L)
  k_int   <- max(4L, k_depth - 1L)
  
  # eval() required: bquote() alone returns a call, which mvgam 2.0 refuses
  trend_form <- eval(bquote(~
                              t2(breed_season_depth, dry_days, k = .(k_int)) +
                              AR(p = 1)
  ))
  
  model <- mvgam::mvgam(
    formula       = count ~ -1 + series,
    trend_formula = trend_form,
    data          = train,
    newdata       = test,
    family        = family,
    chains        = config$chains        %||% 4L,
    iter          = (config$burnin       %||% 1000L) +
      (config$samples      %||% 1000L),
    warmup        = config$burnin        %||% 1000L,
    control       = list(
      adapt_delta   = config$adapt_delta   %||% 0.99,
      max_treedepth = config$max_treedepth %||% 12L
    ),
    silent        = 2
  )
  
  fc   <- mvgam::forecast(model, newdata = test)
  crps <- tryCatch(
    extract_crps_mvgam(fc, "ar_exog_plus"),
    error = function(e) {
      warning("CRPS extraction failed for ar_exog_plus: ",
              conditionMessage(e), call. = FALSE)
      tibble::tibble()
    }
  )
  
  list(fc = fc, crps = crps)
}