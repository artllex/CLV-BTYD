# BTYD BGNBD 

for (coh in 1L:nrow(cohorts_data_params)) {
  print(coh)
  if (!"pred_bgnbd" %in% names(cohorts[[coh]]$cbs)) {
    model_name <- "BGNBD"
    
    if (coh == 1) {
      value <- c(1, 3, 1, 3)
    } else {
      value <- cohorts[[coh-1]]$params$bgnbd
      names(value) <- NULL
    }
    cohorts[[coh]]$params$bgnbd <- BTYD::bgnbd.EstimateParameters(cohorts[[coh]]$cbs, 
                                                                  max.param.value = max.param.value,
                                                                  par.start = value) 
    
    if(is.na(cohorts[[coh]]$params$bgnbd[1])) {
      cohorts[[coh]]$params$bgnbd <- cohorts[[coh - 1]]$params$bgnbd
    } 
    names(cohorts[[coh]]$params$bgnbd) <- c("r", "alpha", "a", "b")
    cohorts[[coh]]$cbs$pred_bgnbd <- 
      bgnbd.ConditionalExpectedTransactions(
        params = cohorts[[coh]]$params$bgnbd, 
        T.star = cohorts[[coh]]$pred_len, 
        x = cohorts[[coh]]$cbs$x, 
        t.x = cohorts[[coh]]$cbs$t.x, 
        T.cal = cohorts[[coh]]$cbs$T.cal)
    
    cohorts[[coh]]$cbs$predicted <- cohorts[[coh]]$cbs$pred_bgnbd
    
    cohorts[[coh]]$log_lik$bgnbd <- bgnbd.cbs.LL(cohorts[[coh]]$params$bgnbd, cohorts[[coh]]$cbs) 
    
    cohorts[[coh]]$cbs$pAlive_bgnbd <- 
      bgnbd.PAlive(
        params = cohorts[[coh]]$params$bgnbd, 
        x = cohorts[[coh]]$cbs$x, 
        t.x = cohorts[[coh]]$cbs$t.x, 
        T.cal = cohorts[[coh]]$cbs$T.cal)
    
    # Classification 
    cohorts[[coh]]$plot$PAlive_density[[tolower(model_name)]] <- 
      quote(plot(density(cohorts[[coh]]$cbs$pAlive_bgnbd), main = "PAlive density"))
    
    cohorts[[coh]]$cbs$pAlive_bgnbd_th <- ifelse(cohorts[[coh]]$cbs$pAlive_bgnbd >= 0.5, 1, 0) 
    cohorts[[coh]]$cbs$actual_pAlive <- ifelse(cohorts[[coh]]$cbs$actual > 0, 1, 0) 

    confusion_matrix <- table(Predicted = factor(cohorts[[coh]]$cbs$pAlive_bgnbd_th, levels = c(0, 1)), 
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
    tryCatch({
      # Próba z censor = 7
      cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- 
        suppressWarnings(bgnbd.PlotFrequencyInCalibration_fix(cohorts[[coh]]$params$bgnbd, 
                                                              select(cohorts[[coh]]$cbs, cust, x, T.cal), 
                                                              censor = 7, plotZero = TRUE))
    }, error = function(e7) {
      message("Błąd przy wywołaniu dla censor = 7: ", e7$message)
      message("Próba z parametrem censor = 6")
      
      tryCatch({
        # Próba z censor = 6
        cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- 
          suppressWarnings(bgnbd.PlotFrequencyInCalibration_fix(cohorts[[coh]]$params$bgnbd, 
                                                                select(cohorts[[coh]]$cbs, cust, x, T.cal), 
                                                                censor = 6, plotZero = TRUE))
      }, error = function(e6) {
        message("Błąd przy wywołaniu dla censor = 6: ", e6$message)
        message("Próba z parametrem censor = 5")
        
        tryCatch({
          # Próba z censor = 5
          cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- 
            suppressWarnings(bgnbd.PlotFrequencyInCalibration_fix(cohorts[[coh]]$params$bgnbd, 
                                                                  select(cohorts[[coh]]$cbs, cust, x, T.cal), 
                                                                  censor = 5, plotZero = TRUE))
        }, error = function(e5) {
          message("Błąd przy wywołaniu dla censor = 5: ", e5$message)
          message("Próba z parametrem censor = 4")
          
          tryCatch({
            # Próba z censor = 4
            cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- 
              suppressWarnings(bgnbd.PlotFrequencyInCalibration_fix(cohorts[[coh]]$params$bgnbd, 
                                                                    select(cohorts[[coh]]$cbs, cust, x, T.cal), 
                                                                    censor = 4, plotZero = TRUE))
          }, error = function(e4) {
            message("Błąd przy wywołaniu dla censor = 4: ", e4$message)
            message("Próba z parametrem censor = 3")
            
            tryCatch({
              # Próba z censor = 3
              cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- 
                suppressWarnings(bgnbd.PlotFrequencyInCalibration_fix(cohorts[[coh]]$params$bgnbd, 
                                                                      select(cohorts[[coh]]$cbs, cust, x, T.cal), 
                                                                      censor = 3, plotZero = TRUE))
            }, error = function(e3) {
              message("Błąd przy wywołaniu dla censor = 3: ", e3$message)
              message("Próba z parametrem censor = 2")
              
              tryCatch({
                # Próba z censor = 2
                cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- 
                  suppressWarnings(bgnbd.PlotFrequencyInCalibration_fix(cohorts[[coh]]$params$bgnbd, 
                                                                        select(cohorts[[coh]]$cbs, cust, x, T.cal), 
                                                                        censor = 2, plotZero = TRUE))
              }, error = function(e2) {
                message("Błąd przy wywołaniu dla censor = 2: ", e2$message)
                message("Próba z parametrem censor = 1")
                
                tryCatch({
                  # Próba z censor = 1
                  cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- 
                    suppressWarnings(bgnbd.PlotFrequencyInCalibration_fix(cohorts[[coh]]$params$bgnbd, 
                                                                          select(cohorts[[coh]]$cbs, cust, x, T.cal), 
                                                                          censor = 1, plotZero = TRUE))
                }, error = function(e1) {
                  message("Błąd przy wywołaniu dla censor = 1: ", e1$message)
                  message("Wszystkie próby nie powiodły się dla kohorty ", coh)
                })
              })
            })
          })
        })
      })
    })
    if (exists('data_freq_plot')) {
      cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- data_freq_plot ; rm(data_freq_plot)
    }
    dev.off() 
    source("~/btyd valid.R")
    
    cohorts[[coh]]$plot$tracking_inc[[tolower(model_name)]] <- 
      quote(bgnbd.PlotTrackingInc(cohorts[[coh]]$params$bgnbd, 
                                  T.cal = cohorts[[coh]]$cbs$T.cal,
                                  T.tot = max(cohorts[[coh]]$cbs$T.cal + cohorts[[coh]]$cbs$T.star),
                                  actual.inc.tracking.data = elog2inc(cohorts[[coh]]$clog, by = 7))) 
    cohorts[[coh]]$plot$tracking_cum[[tolower(model_name)]] <- 
      quote(bgnbd.PlotTrackingCum(cohorts[[coh]]$params$bgnbd, 
                                  T.cal = cohorts[[coh]]$cbs$T.cal,
                                  T.tot = max(cohorts[[coh]]$cbs$T.cal + cohorts[[coh]]$cbs$T.star),
                                  actual.cu.tracking.data = elog2cum(cohorts[[coh]]$clog, by = 7)))
    
    cohorts[[coh]]$plot$dropout[[tolower(model_name)]] <- quote(bgnbd.PlotDropoutRateHeterogeneity(cohorts[[coh]]$params$bgnbd))
    cohorts[[coh]]$plot$transaction_rate[[tolower(model_name)]] <- quote(bgnbd.PlotTransactionRateHeterogeneity(cohorts[[coh]]$params$bgnbd))
    
    cohorts[[coh]]$plot$FreqVsConditionalExpectFreq[[tolower(model_name)]] <- 
      quote(bgnbd.PlotFreqVsConditionalExpectedFrequency(
      params = cohorts[[coh]]$params$bgnbd,
      T.star = max(cohorts[[coh]]$cbs$T.star),
      cal.cbs = cohorts[[coh]]$cbs,
      x.star = cohorts[[coh]]$cbs$actual, censor = 7))
    
    cohorts[[coh]]$plot$RecencyVsConditionalExpectFreq[[tolower(model_name)]] <- 
      quote(bgnbd.PlotRecVsConditionalExpectedFrequency(
        params = cohorts[[coh]]$params$bgnbd,
        T.star = max(cohorts[[coh]]$cbs$T.star),
        cal.cbs = cohorts[[coh]]$cbs,
        x.star = cohorts[[coh]]$cbs$actual))
    
    find_best_t_binary <- function(param, max_t) {
      calculate_difference <- \(t) {
        expected_value <- bgnbd.Expectation(param, t = t, hardie = FALSE)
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
      best_value <- bgnbd.Expectation(param, t = best_t, hardie = FALSE)
      return(list(best_t = best_t, best_value = best_value))
    }
    
    if (time.unit == 'week') max_t <- 52 
    if (time.unit == 'day') max_t <- 365 
    result <- find_best_t_binary(cohorts[[coh]]$params$bgnbd, max_t = max_t * 100)
    
    cohorts[[coh]]$avg_time_to_return[[tolower(model_name)]] <- result$best_t 
    rm(max_t, result, value)
  }
}
