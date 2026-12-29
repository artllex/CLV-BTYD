# BTYD PNBD

for (coh in 1L:nrow(cohorts_data_params)) {
  if ("pred_pnbd" %in% names(cohorts[[coh]]$cbs)) {
    model_name <- "PNBD"
    cohorts[[coh]]$params$pnbd <- BTYD::pnbd.EstimateParameters(cohorts[[coh]]$cbs[, c("x", "t.x", "T.cal")]) 
    names(cohorts[[coh]]$params$pnbd) <- c("r", "alpha", "s", "beta")
    cohorts[[coh]]$cbs$pred_pnbd <- 
      pnbd.ConditionalExpectedTransactions(
        params = cohorts[[coh]]$params$pnbd, 
        T.star = cohorts[[coh]]$pred_len, 
        x = cohorts[[coh]]$cbs$x, 
        t.x = cohorts[[coh]]$cbs$t.x, 
        T.cal = cohorts[[coh]]$cbs$T.cal)
    
    cohorts[[coh]]$cbs$predicted <- cohorts[[coh]]$cbs$pred_pnbd
    cohorts[[coh]]$log_lik$pnbd <- pnbd.cbs.LL(cohorts[[coh]]$params$pnbd, cohorts[[coh]]$cbs[, c("x", "t.x", "T.cal")]) 
    # Freq. plot 
    cohorts[[coh]]$plot$Frequency[[tolower(model_name)]] <- list()
    pdf(NULL)
    tryCatch({
      cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- 
        suppressWarnings(pnbd.PlotFrequencyInCalibration_fix(cohorts[[coh]]$params$pnbd, 
                                                             select(cohorts[[coh]]$cbs, cust, x, T.cal), 
                                                             censor = 7, plotZero = TRUE))
    }, error = function(e) {
      message("Błąd przy wywołaniu dla kohorty ", coh, ": ", e$message)
      message("Próba z parametrem censor = 6")
      data_freq_plot <<- suppressWarnings(pnbd.PlotFrequencyInCalibration_fix(cohorts[[coh]]$params$pnbd, 
                                                                              select(cohorts[[coh]]$cbs, cust, x, T.cal), 
                                                                              censor = 6, plotZero = TRUE))
    })  
    if (exists('data_freq_plot')) {
      cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data <- data_freq_plot ; rm(data_freq_plot)
    }
    dev.off() 
    source("~/btyd valid.R")
    
    cohorts[[coh]]$plot$tracking_inc[[tolower(model_name)]] <- 
      quote(pnbd.PlotTrackingInc(cohorts[[coh]]$params$pnbd, 
                                 T.cal = cohorts[[coh]]$cbs$T.cal,
                                 T.tot = max(cohorts[[coh]]$cbs$T.cal + cohorts[[coh]]$cbs$T.star),
                                 actual.inc.tracking.data = elog2inc(cohorts[[coh]]$clog, by = 7))) 
    cohorts[[coh]]$plot$tracking_cum[[tolower(model_name)]] <- 
      quote(pnbd.PlotTrackingCum(cohorts[[coh]]$params$pnbd, 
                                 T.cal = cohorts[[coh]]$cbs$T.cal,
                                 T.tot = max(cohorts[[coh]]$cbs$T.cal + cohorts[[coh]]$cbs$T.star),
                                 actual.cu.tracking.data = elog2cum(cohorts[[coh]]$clog, by = 7)))
  }
}