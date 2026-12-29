# btyd BGNBD 
coh <- 1 
for (coh in 1L:nrow(cohorts_data_params)) {
  model_name <- "BGNBD" ;  print(paste("validation", model_name, coh)) 
  
  # Classification 
  cohorts[[coh]]$cbs$pAlive_bgnbd_th <- ifelse(cohorts[[coh]]$cbs$pAlive_bgnbd >= 0.5, 1, 0) 
  cohorts[[coh]]$cbs$actual_pAlive <- ifelse(cohorts[[coh]]$cbs$actual > 0, 1, 0) 
  
  confusion_matrix <- table(Predicted = factor(cohorts[[coh]]$cbs$pAlive_bgnbd_th, levels = c(0, 1)), 
                            Actual = factor(cohorts[[coh]]$cbs$actual_pAlive, levels = c(0, 1)))
  
  TP <- confusion_matrix[2, 2] ; TN <- confusion_matrix[1, 1]
  FP <- confusion_matrix[2, 1] ; FN <- confusion_matrix[1, 2]
  accuracy <- (TP + TN) / sum(confusion_matrix)
  precision <- TP / (TP + FP)
  cohorts[[coh]]$confusion_matrix[[tolower(model_name)]] <- 
    as.matrix(confusion_matrix) %>% rbind(acc_prec = paste0(round(c(accuracy, precision) * 100, 0), "%"))
  rm(confusion_matrix, TP, TN, FP, FN, accuracy, precision)
  
  # Freq. plot 
  cohorts[[coh]]$plot$Frequency[[tolower(model_name)]] <- list()
  pdf(NULL) ; tryCatch({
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
  }) ; if (exists('data_freq_plot')) {
    cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- data_freq_plot ; rm(data_freq_plot)
  } ; dev.off() 
  
  source("~/btyd valid.R")
}
