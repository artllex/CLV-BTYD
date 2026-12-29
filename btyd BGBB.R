# BTYD BGBB 
coh <- 1
for (coh in 1L:nrow(cohorts_data_params)) {
  if (!"pred_bgbb" %in% names(cohorts[[coh]]$cbs)) {
    model_name <- "BGBB"
    
    cohorts[[coh]]$cbs$x
    cohorts[[coh]]$cbs$t.x
    cohorts[[coh]]$cbs$T.cal
    
    data(donationsSummary)
    
    # Niestety nie wygeneruję RF.matrix 
    
    cohorts[[coh]]$params$bgbb <- BTYD::bgbb.EstimateParameters(cohorts[[coh]]$cbs) 
    names(cohorts[[coh]]$params$bgbb) <- c("r", "alpha", "a", "b")
    cohorts[[coh]]$cbs$pred_bgbb <- 
      bgbb.ConditionalExpectedTransactions(
        params = cohorts[[coh]]$params$bgbb, 
        T.star = cohorts[[coh]]$pred_len, 
        x = cohorts[[coh]]$cbs$x, 
        t.x = cohorts[[coh]]$cbs$t.x, 
        T.cal = cohorts[[coh]]$cbs$T.cal)
    
    cohorts[[coh]]$cbs$pAlive_bgbb <- 
      bgbb.PAlive(
        params = cohorts[[coh]]$params$bgbb, 
        x = cohorts[[coh]]$cbs$x, 
        t.x = cohorts[[coh]]$cbs$t.x, 
        T.cal = cohorts[[coh]]$cbs$T.cal)
    cohorts[[coh]]$plot$PAlive_density[[tolower(model_name)]] <- quote(plot(density(cohorts[[coh]]$cbs$pAlive_bgbb)))
    
    cohorts[[coh]]$cbs$predicted <- cohorts[[coh]]$cbs$pred_bgbb
    cohorts[[coh]]$log_lik$bgbb <- bgbb.cbs.LL(cohorts[[coh]]$params$bgbb, cohorts[[coh]]$cbs) 
    
    # Freq. plot 
    cohorts[[coh]]$plot$Frequency[[tolower(model_name)]] <- list()
    pdf(NULL)
    tryCatch({
      cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- 
        suppressWarnings(bgbb.PlotFrequencyInCalibration_fix(cohorts[[coh]]$params$bgbb, 
                                                              select(cohorts[[coh]]$cbs, cust, x, T.cal), 
                                                              censor = 7, plotZero = TRUE))
    }, error = function(e) {
      message("Błąd przy wywołaniu dla kohorty ", coh, ": ", e$message)
      message("Próba z parametrem censor = 6")
      data_freq_plot <<- suppressWarnings(bgbb.PlotFrequencyInCalibration_fix(cohorts[[coh]]$params$bgbb, 
                                                                               select(cohorts[[coh]]$cbs, cust, x, T.cal), 
                                                                               censor = 6, plotZero = TRUE))
    })  
    if (exists('data_freq_plot')) {
      cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- data_freq_plot ; rm(data_freq_plot)
    }
    dev.off() 
    source("~/btyd valid.R")
    
    cohorts[[coh]]$plot$tracking_inc[[tolower(model_name)]] <- 
      quote(bgbb.PlotTrackingInc(cohorts[[coh]]$params$bgbb, 
                                  T.cal = cohorts[[coh]]$cbs$T.cal,
                                  T.tot = max(cohorts[[coh]]$cbs$T.cal + cohorts[[coh]]$cbs$T.star),
                                  actual.inc.tracking.data = elog2inc(cohorts[[coh]]$clog, by = 7))) 
    cohorts[[coh]]$plot$tracking_cum[[tolower(model_name)]] <- 
      quote(bgbb.PlotTrackingCum(cohorts[[coh]]$params$bgbb, 
                                  T.cal = cohorts[[coh]]$cbs$T.cal,
                                  T.tot = max(cohorts[[coh]]$cbs$T.cal + cohorts[[coh]]$cbs$T.star),
                                  actual.cu.tracking.data = elog2cum(cohorts[[coh]]$clog, by = 7)))
    
    cohorts[[coh]]$plot$dropout[[tolower(model_name)]] <- quote(bgbb.PlotDropoutRateHeterogeneity(cohorts[[coh]]$params$bgbb))
    cohorts[[coh]]$plot$transaction_rate[[tolower(model_name)]] <- quote(bgbb.PlotTransactionRateHeterogeneity(cohorts[[coh]]$params$bgbb))
    
    cohorts[[coh]]$plot$FreqVsConditionalExpectFreq[[tolower(model_name)]] <- 
      quote(bgbb.PlotFreqVsConditionalExpectedFrequency(
        params = cohorts[[coh]]$params$bgbb,
        T.star = max(cohorts[[coh]]$cbs$T.star),
        cal.cbs = cohorts[[coh]]$cbs,
        x.star = cohorts[[coh]]$cbs$actual, censor = 7))
    
    cohorts[[coh]]$plot$RecencyVsConditionalExpectFreq[[tolower(model_name)]] <- 
      quote(bgbb.PlotRecVsConditionalExpectedFrequency(
        params = cohorts[[coh]]$params$bgbb,
        T.star = max(cohorts[[coh]]$cbs$T.star),
        cal.cbs = cohorts[[coh]]$cbs,
        x.star = cohorts[[coh]]$cbs$actual))
    
    find_best_t_binary <- function(param, max_t = 52000) {
      calculate_difference <- function(t) {
        expected_value <- bgbb.Expectation(param, t = t, hardie = FALSE)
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
      best_value <- bgbb.Expectation(param, t = best_t, hardie = FALSE)
      return(list(best_t = best_t, best_value = best_value))
    }
    
    if (time.unit == 'week') max_t <- 52 
    if (time.unit == 'day') max_t <- 365 
    result <- find_best_t_binary(cohorts[[coh]]$params$bgbb, max_t = max_t * 100)
    
    cohorts[[coh]]$avg_time_to_return[[tolower(model_name)]] <- result$best_t 
  }
}
