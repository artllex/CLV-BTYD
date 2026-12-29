# btyd BGCNBD 
coh <- 1 
for (coh in 1L:nrow(cohorts_data_params)) {
  model_name <- "BGCNBD" ;  print(paste("prediction", model_name, coh)) 
  
  cohorts[[coh]]$cbs$pred_bgcnbd <- 
    bgcnbd.ConditionalExpectedTransactions(
      params = cohorts[[coh]]$params$bgcnbd, 
      T.star = cohorts[[coh]]$pred_len, 
      x = cohorts[[coh]]$cbs$x, 
      t.x = cohorts[[coh]]$cbs$t.x, 
      T.cal = cohorts[[coh]]$cbs$T.cal)
  
  if (!is.na(cohorts[[coh]]$pred_len_End)) {
    pred_End <- 
      bgcnbd.ConditionalExpectedTransactions(
        params = cohorts[[coh]]$params$bgcnbd, 
        T.star = cohorts[[coh]]$pred_len_End, 
        x = cohorts[[coh]]$cbs$x, 
        t.x = cohorts[[coh]]$cbs$t.x, 
        T.cal = cohorts[[coh]]$cbs$T.cal)
    cohorts[[coh]]$cbs$pred_bgcnbd <- cohorts[[coh]]$cbs$pred_bgcnbd - pred_End ; rm(pred_End)
  } 
  cohorts[[coh]]$cbs$predicted <- cohorts[[coh]]$cbs$pred_bgcnbd
  
  cohorts[[coh]]$cbs$pAlive_bgcnbd <- 
    bgcnbd.PAlive(
      params = cohorts[[coh]]$params$bgcnbd, 
      x = cohorts[[coh]]$cbs$x, 
      t.x = cohorts[[coh]]$cbs$t.x, 
      T.cal = cohorts[[coh]]$cbs$T.cal)
  cohorts[[coh]]$plot$PAlive_density[[tolower(model_name)]] <- quote(plot(density(cohorts[[coh]]$cbs$pAlive_bgcnbd), 
                                                                          main = "PAlive density"))
  
}
