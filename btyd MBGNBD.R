# MBGNBD 
coh <- 1 
for (coh in 1L:nrow(cohorts_data_params)) {
  if (!"pred_mbgnbd" %in% names(cohorts[[coh]]$cbs)) {
    model_name <- "MBGNBD"
    tryCatch({
      cohorts[[coh]]$params$mbgnbd <- BTYDplus::mbgnbd.EstimateParameters(cohorts[[coh]]$cbs, max.param.value = max.param.value)
    }, error = function(e) {
      message("Błąd w wywołaniu dla kohorty ", coh, ": ", e$message)
      message("Próba z parametrem k = 2")
      cohorts[[coh]]$params$mbgnbd <<- BTYDplus::mbgcnbd.EstimateParameters(cohorts[[coh]]$cbs, k = 2, max.param.value = max.param.value)
    })
    
    cohorts[[coh]]$cbs$pred_mbgnbd <- 
      BTYDplus::mbgcnbd.ConditionalExpectedTransactions(
        params = cohorts[[coh]]$params$mbgnbd, 
        T.star = cohorts[[coh]]$pred_len, 
        x = cohorts[[coh]]$cbs$x, 
        t.x = cohorts[[coh]]$cbs$t.x, 
        T.cal = cohorts[[coh]]$cbs$T.cal)
    
    cohorts[[coh]]$cbs$predicted <- cohorts[[coh]]$cbs$pred_mbgnbd
    cohorts[[coh]]$log_lik$mbgnbd <- mbgcnbd.cbs.LL(cohorts[[coh]]$params$mbgnbd, cohorts[[coh]]$cbs) 
    
    cohorts[[coh]]$cbs$pAlive_mbgnbd <- 
      mbgcnbd.PAlive(
        params = cohorts[[coh]]$params$mbgnbd, 
        x = cohorts[[coh]]$cbs$x, 
        t.x = cohorts[[coh]]$cbs$t.x, 
        T.cal = cohorts[[coh]]$cbs$T.cal)
    cohorts[[coh]]$plot$PAlive_density[[tolower(model_name)]] <- quote(plot(density(cohorts[[coh]]$cbs$pAlive_mbgnbd)))
    
    # Freq. plot 
    cohorts[[coh]]$plot$Frequency[[tolower(model_name)]] <- list()
    pdf(NULL)
    withCallingHandlers({
      cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- 
        mbgcnbd.PlotFrequencyInCalibration(cohorts[[coh]]$params$mbgnbd, cohorts[[coh]]$cbs)
    }, warning = function(w) {
      message("Ostrzeżenie przy wywołaniu dla kohorty ", coh, ": ", w$message)
      message("Próba z parametrem censor = 6")
      data_freq_plot <<- mbgcnbd.PlotFrequencyInCalibration(cohorts[[coh]]$params$mbgnbd, cohorts[[coh]]$cbs, censor = 6)
      invokeRestart("muffleWarning")
    })  
    if (exists('data_freq_plot')) {
      cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- data_freq_plot ; rm(data_freq_plot)
    }
    dev.off() 
    source("~/btyd valid.R")
    
    cohorts[[coh]]$plot$tracking_inc[[tolower(model_name)]] <- 
      quote(bgcnbd.PlotTrackingInc(cohorts[[coh]]$params$mbgnbd, 
                                   T.cal = cohorts[[coh]]$cbs$T.cal,
                                   T.tot = max(cohorts[[coh]]$cbs$T.cal + cohorts[[coh]]$cbs$T.star),
                                   actual.inc.tracking.data = elog2inc(cohorts[[coh]]$clog, by = 7))) 
    cohorts[[coh]]$plot$tracking_cum[[tolower(model_name)]] <- 
      quote(bgcnbd.PlotTrackingCum(cohorts[[coh]]$params$mbgnbd, 
                                   T.cal = cohorts[[coh]]$cbs$T.cal,
                                   T.tot = max(cohorts[[coh]]$cbs$T.cal + cohorts[[coh]]$cbs$T.star),
                                   actual.cu.tracking.data = elog2cum(cohorts[[coh]]$clog, by = 7)))
    
    cohorts[[coh]]$plot$FreqVsConditionalExpectFreq[[tolower(model_name)]] <- 
      quote(mbgcnbd.PlotFreqVsConditionalExpectedFrequency(
        params = cohorts[[coh]]$params$mbgnbd,
        T.star = max(cohorts[[coh]]$cbs$T.star),
        cal.cbs = cohorts[[coh]]$cbs,
        x.star = cohorts[[coh]]$cbs$actual, censor = 7))
    
    cohorts[[coh]]$plot$RecencyVsConditionalExpectFreq[[tolower(model_name)]] <- 
      quote(mbgcnbd.PlotRecVsConditionalExpectedFrequency(
        params = cohorts[[coh]]$params$mbgnbd,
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
    result <- find_best_t_binary(cohorts[[coh]]$params$mbgnbd, max_t = max_t * 100)
    
    cohorts[[coh]]$avg_time_to_return[[tolower(model_name)]] <- result$best_t 
    rm(max_t, result)
  }
}
