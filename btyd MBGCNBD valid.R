# btyd MBGCNBD 
coh <- 1 
for (coh in 1L:nrow(cohorts_data_params)) {
  model_name <- "MBGCNBD" ;  print(paste("validation", model_name, coh)) 
  
  # Classification 
  cohorts[[coh]]$cbs$pAlive_mbgcnbd_th <- ifelse(cohorts[[coh]]$cbs$pAlive_mbgcnbd >= 0.5, 1, 0) 
  cohorts[[coh]]$cbs$actual_pAlive <- ifelse(cohorts[[coh]]$cbs$actual > 0, 1, 0) 
  
  confusion_matrix <- table(Predicted = factor(cohorts[[coh]]$cbs$pAlive_mbgcnbd_th, levels = c(0, 1)), 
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
  pdf(NULL) ; withCallingHandlers({
    cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- 
      mbgcnbd.PlotFrequencyInCalibration(cohorts[[coh]]$params$mbgcnbd, cohorts[[coh]]$cbs)
  }, warning = function(w) {
    message("Ostrzeżenie przy wywołaniu dla kohorty ", coh, ": ", w$message)
    message("Próba z parametrem censor = 6")
    data_freq_plot <<- mbgcnbd.PlotFrequencyInCalibration(cohorts[[coh]]$params$mbgcnbd, cohorts[[coh]]$cbs, censor = 6)
    invokeRestart("muffleWarning")
  }) ; if (exists('data_freq_plot')) {
    cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- data_freq_plot ; rm(data_freq_plot)
  } ; dev.off() 
  
  source("~/btyd valid.R")
}
