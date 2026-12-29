# single cohort generate list 

cohort <- list()
cohort$cohorts_data_params <- cohorts_data_params[coh, ] 

# acq_min <- cohort$cohorts_data_params[coh, ]$Acq_from
# acq_max <- cohort$cohorts_data_params[coh, ]$Acq_to
# ret_max <- cohort$cohorts_data_params[coh, ]$Target_to

acq_min <- as.Date(cohort$cohorts_data_params$Acq_from)
acq_max <- as.Date(cohort$cohorts_data_params$Acq_to)
ret_max <- as.Date(cohort$cohorts_data_params$Target_to)
cohort_name <- paste("Acq:", acq_min, "-", acq_max, "Test_to:", ret_max)
cohort$cohort_name <- cohort_name 

cohort$sql_query <- 
  paste0(
    "\nSELECT cust, date, sales\n",
    "FROM analizy.summary.temp_v_CLV_forecast_dataset\n",
    "WHERE acquisition BETWEEN '", acq_min, "' AND '", acq_max, "'\n", 
    "AND date <= '", ret_max, "'\n", 
    "AND dept_id IN (2, 3)\n", 
    "ORDER BY cust, date\n\n"
  ) ; # cat(cohort$sql_query)

# STATIC COV 
cohort$sql_query_cov_stat <- 
  paste0(
    "\n
SELECT cust
     , sales -- 
     , CONVERT(NVARCHAR(3), MONTH(acquisition))     as acq_month -- 
     , PAX -- 
     , PAX_sum -- 
     , CONVERT(NVARCHAR(3), dept_id)                as dept_id -- 
     , CONVERT(NVARCHAR(3), lastMinute)             as lastMinute -- 
     , CONVERT(NVARCHAR(3), gender_id)              as gender_id -- 
     , client_age -- 
    -- , Lat -- 
     , Long -- 
     , CASE
           WHEN client_age BETWEEN 25 and 35 THEN '2535'
           WHEN client_age BETWEEN 42 and 58 THEN '4258'
           ELSE 'oth' END                           as client_young -- 
    -- , dayToStart -- 
    -- , CONVERT(NVARCHAR(3), month)                  as month -- 
     , CONVERT(NVARCHAR(3), city_Urban_vs_Rural_id) as city_Urban_vs_Rural_id -- 
     , CONVERT(NVARCHAR(3), citySize_id)            as citySize_id -- 
     , CONVERT(NVARCHAR(3), SquadShort_id)          as SquadShort_id -- 
     , CONVERT(NVARCHAR(3), WOJ)                    as WOJ -- 
     , CONVERT(NVARCHAR(3), Country_exotic)         as Country_exotic
     , CONVERT(NVARCHAR(3), udost_nagrania)         as udost_nagrania -- YOUNG 
     , CONVERT(NVARCHAR(3), reklamacja_decyzja)     as reklamacja_decyzja -- YOUNG 
     , CONVERT(NVARCHAR(3), reklamacja)             as reklamacja -- YOUNG 
     -- , CONVERT(NVARCHAR(3), IIF(gminaType_id IS NULL, 3, gminaType_id)) as gminaType_id --
     --, CASE WHEN city_Urban_vs_Rural_id = 1 and city_lud IS NULL THEN 20000 
     --       WHEN city_Urban_vs_Rural_id != 1 and city_lud IS NULL THEN 2000 
     --       ELSE city_lud 
     --  END as city_lud -- 
     --, CASE WHEN city_Urban_vs_Rural_id = 1 and city_ludNaKm2 IS NULL THEN 1200 
     --       WHEN city_Urban_vs_Rural_id != 1 and city_ludNaKm2 IS NULL THEN 150 
     --       ELSE city_ludNaKm2 
     --  END as city_ludNaKm2  -- 
     , CASE WHEN city_Urban_vs_Rural_id = 1 and city_pow_wHa IS NULL THEN 2700 
            WHEN city_Urban_vs_Rural_id != 1 and city_pow_wHa IS NULL THEN 2000 
            ELSE city_pow_wHa 
       END as city_pow_wHa -- 
     -- ,  hotel_rating -- 
     -- ,  l_opini --
     -- ,  l_opini_wak -- 
     -- ,  ocena_wak -- 
        , CONVERT(NVARCHAR(3), IIF(catering_id IS NULL, 0, catering_id))                     as catering_id -- 
        , IIF(PAX_Adult IS NULL, 0, PAX_Adult)                                               as PAX_Adult -- 
        , PAX_infant -- 
        , hotel_category -- 
     , CONVERT(NVARCHAR(3), IIF(startAt = '1970-01-01', MONTH(date), MONTH(startAt)))       as month_start -- 
     , CONVERT(NVARCHAR(3), IIF(NPS_relation IS NULL, 99, NPS_relation)) as NPS_relation
     , CONVERT(NVARCHAR(3), IIF(NPS_transaction IS NULL, 99, NPS_transaction)) as NPS_transaction
     , CONVERT(NVARCHAR(MAX), IIF(country IS NULL, 'Egzotyka', country)) as country
     , CONVERT(NVARCHAR(MAX), IIF(TourOp IS NULL, 'inny', TourOp)) as TourOp

    \n",
    "FROM analizy.summary.temp_v_CLV_forecast_dataset\n",
    "WHERE acquisition BETWEEN '", acq_min, "' AND '", acq_max, "'\n", 
    "AND date <= '", ret_max, "'\n", 
    "AND nth_purchase = 1\n", 
    "AND dept_id IN (2, 3)\n", 
    "ORDER BY cust\n\n"
  ) ;# cat(cohort$sql_query_cov_stat)

# DYNAMIC COV 
if (weekdays(acq_min) == "Sunday") {
  new_min_date <- acq_min
} else {
  day_difference <- as.numeric(format(acq_min, "%u")) 
  new_min_date <- acq_min - day_difference
}

if (weekdays(ret_max) == "Sunday") {
  new_ret_max <- ret_max
} else {
  day_difference <- as.numeric(format(ret_max, "%u")) 
  new_ret_max <- ret_max - day_difference + 7 
} ; 
cohort$sql_query_cov_dyn <- 
  paste0(
    "\n
WITH withdraw AS (SELECT report_date              AS date,
                         COUNT(DISTINCT order_id) AS withdraws
                  FROM ino.fact.order_item oi
                  WHERE withdrawn_at_date BETWEEN '", new_min_date, "' and '", new_ret_max, "'
                    AND product_type_id IN (1, 7, 16)
                  GROUP BY report_date),

     dt AS (SELECT date,
                   IIF(DATEDIFF(day, '", new_min_date, "', date) % 7 = 0, date, NULL) AS Week,
                   Week_Of_Year
            FROM OLAP.dim.v_DATE_FULL
            WHERE date BETWEEN '", new_min_date, "' AND '", new_ret_max, "'),

     sales AS (SELECT report_date              AS date,
                      COUNT(DISTINCT order_id) AS sales
               FROM ino.fact.order_item oi
               WHERE report_date BETWEEN '", new_min_date, "' and '", new_ret_max, "'
                 AND product_type_id IN (1, 7, 16)
               GROUP BY report_date),

     weekly AS (SELECT dt.Week,
                       SUM(withdraw.withdraws) AS withdraw,
                       SUM(sales.sales)        AS sales,
                       MIN(Week_Of_Year)       AS Week_Of_Year
                FROM dt
                         LEFT JOIN withdraw ON dt.date = withdraw.date
                         LEFT JOIN sales ON dt.date = sales.date
                GROUP BY dt.Week),

     equation AS (SELECT weekly.Week,
                         IIF((withdraw * 1.0 / sales) >= 0.08, withdraw * 1.0 / sales, 0) AS rate,
                         Week_Of_Year
                  FROM weekly),

     equation_max_rate AS (SELECT MAX(rate) AS rate_max
                           FROM equation),

     wr AS (SELECT Week,
                   rate / equation_max_rate.rate_max AS rate_st,
                   Week_Of_Year
            FROM equation
                     CROSS JOIN equation_max_rate),

-- Moving Average Calculation
     wr_moving_avg AS (SELECT wr.Week AS date,
                              wr.rate_st,
                              AVG(wr.rate_st) OVER (
                                  ORDER BY wr.Week
                                  ROWS BETWEEN 1 PRECEDING AND CURRENT ROW
                                  )   AS rate_st_ma,
                              Week_Of_Year
                       FROM wr),

     wwr AS (SELECT wr_moving_avg.date                             as Week,
                   wr_moving_avg.rate_st_ma,
                   CONVERT(VARCHAR(3), Week_Of_Year)              as Week_Of_Year,
                   CONVERT(VARCHAR(3), MONTH(wr_moving_avg.date)) as Month
            FROM wr_moving_avg
            WHERE wr_moving_avg.date BETWEEN '", new_min_date, "' and '", new_ret_max, "')
    
SELECT cust,
       wwr.Week                                  as date,
       --sales,
       --dept_id,
       --lastMinute,
       --WOJ,
       --Country_exotic,
       --client_age,
      -- city_pow_wHa,
      -- PAX_sum,
      -- PAX_infant,
       --hotel_category,
       --SquadShort_id,
       --IIF(catering_id IS NULL, 0, catering_id) as catering_id,
       wwr.rate_st_ma                           as rate_st,
       wwr.Month,
       wwr.Week_Of_Year
    \n",
    "FROM analizy.summary.temp_v_CLV_forecast_dataset fc \n",
    "CROSS JOIN wwr \n", 
    "WHERE acquisition BETWEEN '", acq_min, "' AND '", acq_max, "'\n", 
    "AND wwr.Week BETWEEN '", new_min_date, "' AND '", new_ret_max, "'\n", 
    "AND date <= '", ret_max, "'\n", 
    "AND nth_purchase = 1\n", 
    "AND dept_id IN (2, 3)\n", 
    "ORDER BY cust, wwr.Week \n\n"
  ) ; # cat(cohort$sql_query_cov_dyn)
rm(day_difference, new_ret_max, new_min_date)

# client history log 
if (preload_for_BTYD) {
cohort$clog <- dbGetQuery(polaczenie_hurtownia_master, paste0(cohort$sql_query, collapse = "\n")) 
cohort$clog$cust <- as.factor(cohort$clog$cust)

# cohort$cov_stat <- dbGetQuery(polaczenie_hurtownia_master, paste0(cohort$sql_query_cov_stat, collapse = "\n"))
# cohort$cov_stat$cust <- as.factor(cohort$cov_stat$cust)

# cohort$cov_dyn <- dbGetQuery(polaczenie_hurtownia_master, paste0(cohort$sql_query_cov_dyn, collapse = "\n")) 
# cohort$cov_dyn$cust <- as.factor(cohort$cov_dyn$cust)

cohort$clog <- 
  cohort$clog %>%
  group_by(cust) %>%
  arrange(cust, date) %>%
  mutate(row = rank(date, ties.method = "first")) %>%
  ungroup() ; # print(cohort$clog) 

# real dates 
sales_log_min <- cohort$clog %>% filter(row == 1)
acq_min <- min(sales_log_min$date) 
acq_max <- max(sales_log_min$date) 
ret_max <- max(cohort$clog$date) 

cohort$cohorts_data_params$Acq_from_real <- acq_min
cohort$cohorts_data_params$Acq_to_real <- acq_max
cohort$cohorts_data_params$Target_to_real <- ret_max
rm(sales_log_min, acq_min, acq_max, ret_max)

# plots 
cohort$plot <- list() 

# plotTimingPatterns(cohort$clog, n = 40,
#                    T.cal = cohort$cohorts_data_params$Training_to,
#                    headers = c("Training set", "Test set"),
#                    title = paste("Timing patterns", cohort_name))

# INC
weekly_inc_total <- elog2inc(cohort$clog, by = 30, first = TRUE)
weekly_inc_repeat <- elog2inc(cohort$clog, by = 30, first = FALSE)
incremental_plot <- plot_ly() %>%
  add_lines(x = ~1:length(weekly_inc_total), y = ~weekly_inc_total, name = 'Total', line = list(color = 'blue')) %>%
  add_lines(x = ~1:length(weekly_inc_repeat), y = ~weekly_inc_repeat, name = 'Repeat', line = list(color = 'red')) %>%
  layout(title = paste("Powroty klienta", cohort_name), xaxis = list(title = "Week"), yaxis = list(title = "Transactions"))
# CUM 
weekly_cum_total <- elog2cum(cohort$clog, by = 30, first = TRUE)
weekly_cum_repeat <- elog2cum(cohort$clog, by = 30, first = FALSE)
cumulative_plot <- plot_ly() %>%
  add_lines(x = ~1:length(weekly_cum_total), y = ~weekly_cum_total, name = 'Total', line = list(color = 'blue')) %>%
  add_lines(x = ~1:length(weekly_cum_repeat), y = ~weekly_cum_repeat, name = 'Repeat', line = list(color = 'red')) %>%
  layout(title = "Cumulative", xaxis = list(title = "Week"), yaxis = list(title = "Transactions"))
# INC & CUM 
cohort$plot$tracking_inc_cum <- 
  subplot(cumulative_plot, incremental_plot, nrows = 2)
rm(weekly_inc_total, weekly_inc_repeat, incremental_plot, weekly_cum_total, weekly_cum_repeat, cumulative_plot, cohort_name)

# cbs statistics 
cohort$cbs <- elog2cbs(cohort$clog, 
                       T.tot = cohort$cohorts_data_params$Target_to, 
                       T.cal = cohort$cohorts_data_params$Training_to, 
                       units = time.unit)

if (!is.na(cohort$cohorts_data_params$Target_to_End)) {
  cohort$cbs_End <- elog2cbs(cohort$clog, 
                             T.tot = cohort$cohorts_data_params$Target_to_End, 
                             T.cal = cohort$cohorts_data_params$Training_to, 
                             units = time.unit) %>% select(x.star, sales.star)
  
  cohort$cbs$x.star <- cohort$cbs$x.star - cohort$cbs_End$x.star
  cohort$cbs$sales.star <- cohort$cbs$sales.star - cohort$cbs_End$sales.star
  } 

names(cohort$cbs)[which(names(cohort$cbs) == 'x.star')] <- c("actual")
cohort$cbs$predicted <- NA
#cohort$cbs <- filter(cohort$cbs, x > 0)
# cohort$cbs <- filter(cohort$cbs, x < 7)
#print(cohort$cbs)

# clvtools df 
cohort$clvtools <- clvdata(cohort$clog,
                           date.format = "ymd",
                           time.unit = substr(time.unit, 1, 1),
                           estimation.split = cohort$cohorts_data_params$Training_to,
                           name.id = "cust",
                           name.date = "date",
                           name.price = "sales")
#print(cohort$clvtools)
}

# models 
cohort$models <- list()

# prediction length  
Target_from <- as.Date(cohort$cohorts_data_params$Target_from) 
Target_to <- as.Date(cohort$cohorts_data_params$Target_to) 
Target_to_End <- as.Date(cohort$cohorts_data_params$Target_to_End) 

pred_len <- Target_to - Target_from
pred_len_End <- Target_to_End - Target_from

if (time.unit == 'week') pred_len <- pred_len / 7 
if (time.unit == 'week') pred_len_End <- pred_len_End / 7 

cohort$pred_len <- pred_len[[1]]
cohort$pred_len_End <- pred_len_End[[1]]
rm(Target_from, Target_to, pred_len, pred_len_End)

# model parameters 
cohort$params <- list()

# model log-likehood 
cohort$log_lik <- list()

# model errors 
cohort$model_errors <- list()
