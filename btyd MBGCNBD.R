# btyd MBGCNBD 

for (coh in 1L:nrow(cohorts_data_params)) {
  print(coh)
  #if (!"pred_mbgcnbd" %in% names(cohorts[[coh]]$cbs) * flag) {
    model_name <- "MBGCNBD"
    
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
    
    cohorts[[coh]]$cbs$pred_mbgcnbd <- 
      mbgcnbd.ConditionalExpectedTransactions(
        params = cohorts[[coh]]$params$mbgcnbd, 
        T.star = cohorts[[coh]]$pred_len, 
        x = cohorts[[coh]]$cbs$x, 
        t.x = cohorts[[coh]]$cbs$t.x, 
        T.cal = cohorts[[coh]]$cbs$T.cal)
    
    cohorts[[coh]]$cbs$predicted <- cohorts[[coh]]$cbs$pred_mbgcnbd
    cohorts[[coh]]$log_lik$mbgcnbd <- mbgcnbd.cbs.LL(cohorts[[coh]]$params$mbgcnbd, cohorts[[coh]]$cbs) 
    
    cohorts[[coh]]$cbs$pAlive_mbgcnbd <- 
      mbgcnbd.PAlive(
        params = cohorts[[coh]]$params$mbgcnbd, 
        x = cohorts[[coh]]$cbs$x, 
        t.x = cohorts[[coh]]$cbs$t.x, 
        T.cal = cohorts[[coh]]$cbs$T.cal)
    cohorts[[coh]]$plot$PAlive_density[[tolower(model_name)]] <- quote(plot(density(cohorts[[coh]]$cbs$pAlive_mbgcnbd), main = "PAlive density"))
    
    # Classification 
    cohorts[[coh]]$cbs$pAlive_mbgcnbd_th <- ifelse(cohorts[[coh]]$cbs$pAlive_mbgcnbd >= 0.5, 1, 0) 
    cohorts[[coh]]$cbs$actual_pAlive <- ifelse(cohorts[[coh]]$cbs$actual > 0, 1, 0) 
    
    confusion_matrix <- table(Predicted = factor(cohorts[[coh]]$cbs$pAlive_mbgcnbd_th, levels = c(0, 1)), 
                              Actual = factor(cohorts[[coh]]$cbs$actual_pAlive, levels = c(0, 1)))
    
    TP <- confusion_matrix[2, 2]
    TN <- confusion_matrix[1, 1]
    FP <- confusion_matrix[2, 1]
    FN <- confusion_matrix[1, 2]
    accuracy <- (TP + TN) / sum(confusion_matrix)
    precision <- TP / (TP + FP)
    cohorts[[coh]]$confusion_matrix[[tolower(model_name)]] <- 
      as.matrix(confusion_matrix) %>% rbind(acc_prec = paste0(round(c(accuracy, precision) * 100, 0), "%"))
    rm(confusion_matrix, TP, TN, FP, FN, accuracy, precision)
    
    # Freq. plot 
    cohorts[[coh]]$plot$Frequency[[tolower(model_name)]] <- list()
    pdf(NULL)
    withCallingHandlers({
      cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- 
        mbgcnbd.PlotFrequencyInCalibration(cohorts[[coh]]$params$mbgcnbd, cohorts[[coh]]$cbs)
    }, warning = function(w) {
      message("Ostrzeżenie przy wywołaniu dla kohorty ", coh, ": ", w$message)
      message("Próba z parametrem censor = 6")
      data_freq_plot <<- mbgcnbd.PlotFrequencyInCalibration(cohorts[[coh]]$params$mbgcnbd, cohorts[[coh]]$cbs, censor = 6)
      invokeRestart("muffleWarning")
    })  
    if (exists('data_freq_plot')) {
      cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- data_freq_plot ; rm(data_freq_plot)
    }
    dev.off() 
    source("~/btyd valid.R")
    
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
