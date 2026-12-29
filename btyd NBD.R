# btyd NBD 

for (coh in 1L:nrow(cohorts_data_params)) {
  if (!"pred_nbd" %in% names(cohorts[[coh]]$cbs)) {
    print(coh)
    model_name <- "NBD"
    cohorts[[coh]]$params$nbd <- nbd.EstimateParameters(cohorts[[coh]]$cbs, max.param.value = max.param.value) 
    cohorts[[coh]]$cbs$pred_nbd <- 
      nbd.ConditionalExpectedTransactions(
        params = cohorts[[coh]]$params$nbd, 
        T.star = cohorts[[coh]]$pred_len, 
        x = cohorts[[coh]]$cbs$x, 
        T.cal = cohorts[[coh]]$cbs$T.cal)
    
    cohorts[[coh]]$cbs$predicted <- cohorts[[coh]]$cbs$pred_nbd
    cohorts[[coh]]$log_lik$nbd <- nbd.cbs.LL(cohorts[[coh]]$params$nbd, cohorts[[coh]]$cbs) 
    source("~/btyd valid.R")
    
  }
}
