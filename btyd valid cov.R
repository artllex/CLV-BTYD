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

# Freq. plot 
actual <- cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data %>% filter(variable == 'actual.num.customers') %>% select(value) %>% pull(value)
expected <- cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data %>% filter(variable == 'expected.customers') %>% select(value) %>% pull(value)
expected[is.nan(expected)] <- 0

if (!is.null(actual) & expected[1] > 0) {
  chi_square_test <- chisq.test(x = actual, p = expected / sum(expected))
  # Test chi-square 
  cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$chi_sqr <- chi_square_test 
  
  # barplot 
  data_long <- cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data 
  data_long$variable[which(data_long$variable == "actual.num.customers")] <- "Actual"
  data_long$variable[which(data_long$variable == "expected.customers")] <- "Expected"
  names(data_long) <- c("Category", "Type", "Count")
  cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$plot <- 
  ggplot(data_long, aes(x = Category, y = Count, fill = Type)) +
    geom_bar(stat = "identity", position = "dodge") +
    scale_fill_manual(values = c("skyblue", "orange")) +
    labs(title = paste("Actual vs Expected freqs. chi-sqr p-value:", round(chi_square_test$p.value, 3)),
         x = "Returns", y = "Customers") +
    theme_minimal() + theme(legend.title = element_blank()) +
    geom_text(aes(label = round(Count, 0)), 
              position = position_dodge(width = 1), 
              vjust = -0.6, size = 1.6)
  
  
  rm(chi_square_test, data_long)
} 

rm(actual, expected)
