# validation 

Actual <- sum(cohorts[[coh]]$cbs$actual)
Pred <- round(sum(cohorts[[coh]]$cbs$predicted), 0)

cohorts[[coh]]$model_errors$cohort[[tolower(model_name)]] <- data.frame(
  Model = model_name, 
  Actual = Actual, Pred = Pred, Abs = Pred - Actual, pct = paste0(round((Pred - Actual) * 100 / Actual, 0), "%")) ; rm(Actual, Pred)

cohorts[[coh]]$model_errors$cust[[tolower(model_name)]] <- data.frame(Model = model_name, 
                                               RMSE = Metrics::rmse(cohorts[[coh]]$cbs$predicted, cohorts[[coh]]$cbs$actual), 
                                               MAE =  Metrics::mae(cohorts[[coh]]$cbs$predicted, cohorts[[coh]]$cbs$actual), 
                                               bias = Metrics::bias(cohorts[[coh]]$cbs$predicted, cohorts[[coh]]$cbs$actual), 
                                               MAPE = Metrics::mape(cohorts[[coh]]$cbs$predicted, cohorts[[coh]]$cbs$actual))

cohorts[[coh]]$model_errors$cust_pAlive[[tolower(model_name)]] <- data.frame(Model = model_name, 
                                               RMSE = Metrics::rmse(cohorts[[coh]]$cbs$predicted, cohorts[[coh]]$cbs$actual), 
                                               MAE =  Metrics::mae(cohorts[[coh]]$cbs$predicted, cohorts[[coh]]$cbs$actual), 
                                               bias = Metrics::bias(cohorts[[coh]]$cbs$predicted, cohorts[[coh]]$cbs$actual), 
                                               MAPE = Metrics::mape(cohorts[[coh]]$cbs$predicted, cohorts[[coh]]$cbs$actual))


cohorts[[coh]]$plot$ridge_errors[[tolower(model_name)]] <- 
  ggplot2::ggplot(
    cohorts[[coh]]$cbs, 
    aes(x = predicted, y = as.factor(actual), fill = 0.5 - abs(0.5 - stat(ecdf)))) +
  ggridges::stat_density_ridges(geom = "density_ridges_gradient", calc_ecdf = TRUE) + 
  scale_fill_viridis_c(name = "Prob.", direction = -1, option = "E") + 
  labs(title = paste(model_name, "Density ridges of predicted by actual"), x = "Predicted", y = "Actual") 

# Freq. plot 
actual <- cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data["n.x.actual", ]
expected <- cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data["n.x.expected", ]
expected[is.nan(expected)] <- 0

if (!is.null(actual)) {
  chi_square_test <- chisq.test(x = actual, p = expected / sum(expected))
# Test chi-square 
  cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$chi_sqr <- chi_square_test 

# barplot 
  data <- cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$data
  data <- as.data.frame(t(data))  
  data$Category <- rownames(data) 
  names(data) <- c("Actual", "Expected", "Category")
  data_long <- pivot_longer(data, cols = c("Actual", "Expected"), names_to = "Type", values_to = "Count")
  data_long$Category <- gsub("freq\\.", "", data_long$Category) 

  cohorts[[coh]]$plot$Frequency[[tolower(model_name)]]$plot <- ggplot(data_long, aes(x = Category, y = Count, fill = Type)) +
    geom_bar(stat = "identity", position = "dodge") +
    scale_fill_manual(values = c("skyblue", "orange")) +
    labs(title = paste("Actual vs Expected freqs. chi-sqr p-value:", round(chi_square_test$p.value, 3)),
         x = "Returns", y = "Customers") +
    theme_minimal() + theme(legend.title = element_blank())
  
  rm(chi_square_test, data, data_long)
  } 

rm(actual, expected)
