# btyd MBGCNBD 

for (coh in 1L:nrow(cohorts_data_params)) {
  model_name <- "MBGCNBD" ; print(paste("estimation", model_name, coh)) 
  
  if (own_params) { 
    cohorts[[coh]]$params$mbgcnbd <- after_covid_params[[own_par]]
    if (coh <= 20) cohorts[[coh]]$params$mbgcnbd <- after_covid_params[[own_par0]]
    if (coh > 20 && coh <= 27) cohorts[[coh]]$params$mbgcnbd <- after_covid_params[[own_par1]]
    if (coh >= 31) cohorts[[coh]]$params$mbgcnbd <- after_covid_params[[own_par2]]
  } else {
    tryCatch({
      cohorts[[coh]]$params$mbgcnbd <- BTYDplus::mbgcnbd.EstimateParameters(cohorts[[coh]]$cbs, max.param.value = max.param.value)
    }, error = function(e) {
      message("Błąd w wywołaniu dla kohorty ", coh, ": ", e$message)
      message("Próba z parametrem k = 2")
      cohorts[[coh]]$params$mbgcnbd <<- BTYDplus::mbgcnbd.EstimateParameters(cohorts[[coh]]$cbs, k = 2, max.param.value = max.param.value)
    })
  }
  
  cohorts[[coh]]$log_lik$mbgcnbd <- mbgcnbd.cbs.LL(cohorts[[coh]]$params$mbgcnbd, cohorts[[coh]]$cbs) 
  
  cohorts[[coh]]$plot$tracking_inc[[tolower(model_name)]] <- 
    quote(bgcnbd.PlotTrackingInc(cohorts[[coh]]$params$mbgcnbd, 
                                 T.cal = cohorts[[coh]]$cbs$T.cal,
                                 T.tot = max(cohorts[[coh]]$cbs$T.cal + cohorts[[coh]]$cbs$T.star),
                                 actual.inc.tracking.data = elog2inc(cohorts[[coh]]$clog, by = 7))) 
  cohorts[[coh]]$plot$tracking_cum[[tolower(model_name)]] <- 
    quote(bgcnbd.PlotTrackingCum(cohorts[[coh]]$params$mbgcnbd, 
                                 T.cal = cohorts[[coh]]$cbs$T.cal,
                                 T.tot = max(cohorts[[coh]]$cbs$T.cal + cohorts[[coh]]$cbs$T.star),
                                 actual.cu.tracking.data = elog2cum(cohorts[[coh]]$clog, by = 7)))
  
  cohorts[[coh]]$plot$FreqVsConditionalExpectFreq[[tolower(model_name)]] <- 
    quote(mbgcnbd.PlotFreqVsConditionalExpectedFrequency(
      params = cohorts[[coh]]$params$mbgcnbd,
      T.star = max(cohorts[[coh]]$cbs$T.star),
      cal.cbs = cohorts[[coh]]$cbs,
      x.star = cohorts[[coh]]$cbs$actual, censor = 7))
  
  cohorts[[coh]]$plot$RecencyVsConditionalExpectFreq[[tolower(model_name)]] <- 
    quote(mbgcnbd.PlotRecVsConditionalExpectedFrequency(
      params = cohorts[[coh]]$params$mbgcnbd,
      T.star = max(cohorts[[coh]]$cbs$T.star),
      cal.cbs = cohorts[[coh]]$cbs,
      x.star = cohorts[[coh]]$cbs$actual))
  
  find_best_t_binary <- function(param, max_t) {
    calculate_difference <- \(t) {
      expected_value <- mbgcnbd.Expectation(param, t = t)
      return(abs(expected_value - 1)) 
    }
    left <- 1
    right <- max_t
    best_t <- left
    min_difference <- calculate_difference(best_t)
    
    while (left <= right) {
      mid <- floor((left + right) / 2)
      mid_difference <- calculate_difference(mid)
      
      if (mid_difference < min_difference) {
        best_t <- mid
        min_difference <- mid_difference
      }
      if (mid_difference == 0) {
        break 
      } else if (calculate_difference(mid - 1) < calculate_difference(mid + 1)) {
        right <- mid - 1
      } else {
        left <- mid + 1
      }
    }
    best_value <- mbgcnbd.Expectation(param, t = best_t)
    return(list(best_t = best_t, best_value = best_value))
  }
  
  if (time.unit == 'week') max_t <- 52 
  if (time.unit == 'day') max_t <- 365 
  result <- find_best_t_binary(cohorts[[coh]]$params$mbgcnbd, max_t = max_t * 100)
  
  cohorts[[coh]]$avg_time_to_return[[tolower(model_name)]] <- result$best_t 
  rm(max_t, result)
}
