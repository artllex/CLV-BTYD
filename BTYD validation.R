
model_accuracy <- 
  data.frame(Sprzedaż = sum(wak2cbs$actual), 
             SprzedażPred = round(sum(wak2cbs$predicted)), 
             Sztuki = round(mean(wak2cbs$actual), 2), 
             SztukiPred = round(mean(wak2cbs$predicted), 2),
             RMSE = round(Metrics::rmse(wak2cbs$predicted, wak2cbs$actual), 2),
             SMAPE = round(Metrics::smape(wak2cbs$predicted, wak2cbs$actual), 2)
  )
model_accuracy$`% poprawności` <- 
  100 - round((model_accuracy$Sprzedaż - 
                 model_accuracy$SprzedażPred) 
              / model_accuracy$Sprzedaż * 100, 0)

model_accuracy$`% poprawności ` <- 
  100 - round((model_accuracy$Sztuki - 
                 model_accuracy$SztukiPred) 
              / model_accuracy$Sztuki * 100, 0)

model_accuracy <- 
  model_accuracy %>% 
  select(Sprzedaż, SprzedażPred, `% poprawności`, Sztuki, SztukiPred, `% poprawności `, RMSE, SMAPE)


# Cząstkowe wyniki: 
filtered_model_accuracy <- 
  data.frame(Sprzedaż = NA, SprzedażPred = NA, Sztuki = NA, SztukiPred = NA, RMSE = NA, SMAPE = NA)

for (i in 0:15) {
  wak2cbs_filtered <- wak2cbs %>% select(predicted = predicted, actual = actual)
  wak2cbs_filtered <- filter(wak2cbs_filtered, actual == i)
  filtered_model_accuracy[i + 1, ] <- 
    c(Sprzedaż = sum(wak2cbs_filtered$actual), 
      Predykcja = round(sum(wak2cbs_filtered$predicted), 0), 
      Sztuki = i, 
      me = round(i + mean(-wak2cbs_filtered$actual + wak2cbs_filtered$predicted), 1),
      rmse = round(Metrics::rmse(wak2cbs_filtered$predicted, wak2cbs_filtered$actual), 2),
      smape = round(Metrics::smape(wak2cbs_filtered$predicted, wak2cbs_filtered$actual), 2))
} ; rm(wak2cbs_filtered)

filtered_model_accuracy <- filtered_model_accuracy %>% filter(!is.nan(SztukiPred))

filtered_model_accuracy$`% poprawności` <- 
  100 - round((filtered_model_accuracy$Sprzedaż - 
                 filtered_model_accuracy$SprzedażPred) 
              / filtered_model_accuracy$Sprzedaż * 100, 0)

filtered_model_accuracy$`% poprawności` <- 
  ifelse(filtered_model_accuracy$`% poprawności` == Inf, 0, filtered_model_accuracy$`% poprawności`)

filtered_model_accuracy$`% poprawności ` <- 
  100 - round((filtered_model_accuracy$Sztuki - 
                 filtered_model_accuracy$SztukiPred) 
              / filtered_model_accuracy$Sztuki * 100, 0)

filtered_model_accuracy$`% poprawności ` <- 
  ifelse(filtered_model_accuracy$`% poprawności ` == Inf, 0, filtered_model_accuracy$`% poprawności `)

filtered_model_accuracy <- 
  filtered_model_accuracy %>% 
  select(Sprzedaż, SprzedażPred, `% poprawności`, Sztuki, SztukiPred, `% poprawności `, RMSE, SMAPE)

model_accuracy$`% poprawności ` <- mean(filtered_model_accuracy$`% poprawności `)

print(filtered_model_accuracy)
print(model_accuracy)

# =======  

p <- ggplot(filtered_model_accuracy, aes(x = Sztuki, y = `% poprawności `)) +
  geom_point() +        
  geom_line() +         
  labs(x = "Śr. liczba powrotów",    
       y = "% poprawności ",  
       title = "% poprawności ") + 
  scale_y_continuous(limits = c(0, 100)) 
p_interactive <- ggplotly(p)

print(p_interactive)

