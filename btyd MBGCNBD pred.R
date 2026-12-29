# btyd MBGCNBD 
coh <- 1 
for (coh in 1L:nrow(cohorts_data_params)) {
  model_name <- "MBGCNBD" ;  print(paste("prediction", model_name, coh)) 
  
  cohorts[[coh]]$cbs$pred_mbgcnbd <- 
    mbgcnbd.ConditionalExpectedTransactions(
      params = cohorts[[coh]]$params$mbgcnbd, 
      T.star = cohorts[[coh]]$pred_len, 
      x = cohorts[[coh]]$cbs$x, 
      t.x = cohorts[[coh]]$cbs$t.x, 
      T.cal = cohorts[[coh]]$cbs$T.cal)
  
  if (!is.na(cohorts[[coh]]$pred_len_End)) {
    pred_End <- 
      mbgcnbd.ConditionalExpectedTransactions(
        params = cohorts[[coh]]$params$mbgcnbd, 
        T.star = cohorts[[coh]]$pred_len_End, 
        x = cohorts[[coh]]$cbs$x, 
        t.x = cohorts[[coh]]$cbs$t.x, 
        T.cal = cohorts[[coh]]$cbs$T.cal)
    cohorts[[coh]]$cbs$pred_mbgcnbd <- cohorts[[coh]]$cbs$pred_mbgcnbd - pred_End ; rm(pred_End)
  } 
  cohorts[[coh]]$cbs$predicted <- cohorts[[coh]]$cbs$pred_mbgcnbd
  
  cohorts[[coh]]$cbs$pAlive_mbgcnbd <- 
    mbgcnbd.PAlive(
      params = cohorts[[coh]]$params$mbgcnbd, 
      x = cohorts[[coh]]$cbs$x, 
      t.x = cohorts[[coh]]$cbs$t.x, 
      T.cal = cohorts[[coh]]$cbs$T.cal)
  cohorts[[coh]]$plot$PAlive_density[[tolower(model_name)]] <- quote(plot(density(cohorts[[coh]]$cbs$pAlive_mbgcnbd), 
                                                                          main = "PAlive density"))
  
}
