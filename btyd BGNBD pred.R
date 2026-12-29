# btyd BGNBD 
coh <- 1 
for (coh in 1L:nrow(cohorts_data_params)) {
  model_name <- "BGNBD" ;  print(paste("prediction", model_name, coh)) 
  
  cohorts[[coh]]$cbs$pred_bgnbd <- 
    bgnbd.ConditionalExpectedTransactions(
      params = cohorts[[coh]]$params$bgnbd, 
      T.star = cohorts[[coh]]$pred_len, 
      x = cohorts[[coh]]$cbs$x, 
      t.x = cohorts[[coh]]$cbs$t.x, 
      T.cal = cohorts[[coh]]$cbs$T.cal)
  
  if (!is.na(cohorts[[coh]]$pred_len_End)) {
    pred_End <- 
      bgnbd.ConditionalExpectedTransactions(
        params = cohorts[[coh]]$params$bgnbd, 
        T.star = cohorts[[coh]]$pred_len_End, 
        x = cohorts[[coh]]$cbs$x, 
        t.x = cohorts[[coh]]$cbs$t.x, 
        T.cal = cohorts[[coh]]$cbs$T.cal)
    cohorts[[coh]]$cbs$pred_bgnbd <- cohorts[[coh]]$cbs$pred_bgnbd - pred_End ; rm(pred_End)
  } 
  cohorts[[coh]]$cbs$predicted <- cohorts[[coh]]$cbs$pred_bgnbd
  
  cohorts[[coh]]$cbs$pAlive_bgnbd <- 
    bgnbd.PAlive(
      params = cohorts[[coh]]$params$bgnbd, 
      x = cohorts[[coh]]$cbs$x, 
      t.x = cohorts[[coh]]$cbs$t.x, 
      T.cal = cohorts[[coh]]$cbs$T.cal)
  cohorts[[coh]]$plot$PAlive_density[[tolower(model_name)]] <- quote(plot(density(cohorts[[coh]]$cbs$pAlive_bgnbd), 
                                                                          main = "PAlive density"))
  
}
