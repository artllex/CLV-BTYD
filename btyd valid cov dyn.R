# validation 

Actual <- sum(cohorts[[coh]]$cbs_tools$pnbd_cov$actual)
Pred <- round(sum(cohorts[[coh]]$cbs_tools$pnbd_cov$predicted), 0)

cohorts[[coh]]$model_errors$cohort[[tolower(model_name)]] <- data.frame(
  Model = model_name, 
  Actual = Actual, Pred = Pred, Abs = Pred - Actual, pct = paste0(round((Pred - Actual) * 100 / Actual, 0), "%")) ; rm(Actual, Pred)

cohorts[[coh]]$model_errors$cust[[tolower(model_name)]] <- data.frame(Model = model_name, 
                                                                      RMSE = Metrics::rmse(cohorts[[coh]]$cbs_tools$pnbd_cov$predicted, cohorts[[coh]]$cbs_tools$pnbd_cov$actual), 
                                                                      MAE =  Metrics::mae(cohorts[[coh]]$cbs_tools$pnbd_cov$predicted, cohorts[[coh]]$cbs_tools$pnbd_cov$actual), 
                                                                      bias = Metrics::bias(cohorts[[coh]]$cbs_tools$pnbd_cov$predicted, cohorts[[coh]]$cbs_tools$pnbd_cov$actual), 
                                                                      MAPE = Metrics::mape(cohorts[[coh]]$cbs_tools$pnbd_cov$predicted, cohorts[[coh]]$cbs_tools$pnbd_cov$actual))

cohorts[[coh]]$plot$ridge_errors[[tolower(model_name)]] <- 
  ggplot2::ggplot(
    cohorts[[coh]]$cbs_tools$pnbd_cov, 
    aes(x = predicted, y = as.factor(actual), fill = 0.5 - abs(0.5 - stat(ecdf)))) +
  ggridges::stat_density_ridges(geom = "density_ridges_gradient", calc_ecdf = TRUE) + 
  scale_fill_viridis_c(name = "Prob.", direction = -1, option = "E") + 
  labs(title = paste(model_name, "Density ridges of predicted by actual"), x = "Predicted", y = "Actual") 

