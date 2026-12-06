library(tidyverse)
library(here)
library(patchwork)
library(forecast)
library(scoringutils)
library(formattable)
library(scales)
library(brms)
library(bayesplot)
library(furrr)



plan(multicore, workers = 5)

## Loading data
hosp_df = read_csv(
  here(
    "data/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/prepped-hosp-data.csv"
  )
)
ww_df = read_csv(
  here(
    "data/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/interp-prepped-ww-data.csv"
  )
)

# ## Filtering out tuning period
# hosp_df = hosp_df %>%
#   filter(period != "Tuning")
# ww_df = ww_df %>%
#   filter(period != "Tuning")


# # Checking data
# period_rects = tibble(
#   period = factor(
#     c("Tuning", "Training", "Eval"),
#     levels = c("Tuning", "Training", "Eval")
#   ),
#   xmin = c(
#     as.Date(min(hosp_df$date)),
#     as.Date("2023-10-29"),
#     as.Date("2024-05-11")
#   ),
#   xmax = c(
#     as.Date("2023-10-29"),
#     as.Date("2024-05-11"),
#     as.Date(max(hosp_df$date))
#   )
# )
# hosp_plot = ggplot(
#   hosp_df %>%
#     mutate(
#       period = case_when(
#         period == "Fit" ~ "Training",
#         .default = period
#       ),
#       period = factor(
#         period,
#         levels = c("Tuning", "Training", "Eval")
#       )
#     ),
#   aes(
#     x = date,
#     y = hospitalized_covid_patients,
#     color = county
#   )
# ) +
#   geom_rect(
#     data = period_rects,
#     aes(
#       xmin = xmin,
#       xmax = xmax,
#       fill = period
#     ),
#     ymin = -Inf,
#     ymax = Inf,
#     alpha = 0.30,
#     inherit.aes = FALSE
#   ) +
#   geom_vline(
#     xintercept = as.numeric(as.Date("2023-10-29")),
#     linetype = "dashed"
#   ) +
#   geom_vline(
#     xintercept = as.numeric(as.Date("2024-05-11")),
#     linetype = "dashed"
#   ) +
#   geom_line() +
#   geom_point() +
#   scale_color_manual(
#     breaks = c("Orange", "San Diego", "San Francisco", "California"),
#     values = c("goldenrod2", "indianred2", "steelblue2", "mediumpurple2")
#   ) +
#   scale_fill_manual(
#     values = c(
#       "Tuning"   = "grey85",
#       "Training" = "lightskyblue1",
#       "Eval"     = "moccasin"
#     ),
#     name = "Period"
#   ) +
#   scale_y_continuous(labels = label_number()) +
#   scale_x_date(
#     limits = as.Date(c("2023-07-08", "2024-08-03")),
#     breaks = seq(
#       from = as.Date("2023-07-08"),
#       to   = as.Date("2024-08-03"),
#       by   = "2 weeks"
#     ),
#     date_labels = "%b %d, %Y"
#   ) +
#   labs(
#     title = "Hospital Admissions",
#     x = "Date",
#     y = "Hospital Beds",
#     color = "Period"
#   ) +
#   theme_bw() +
#   theme(
#     axis.text.x = element_text(angle = 45, hjust=1),
#     #plot.background = element_rect(fill = "whitesmoke"),
#     strip.background = element_blank(),
#     panel.border = element_rect(colour = "black", fill = NA),
#     plot.title = element_text(face = "bold"),
#     plot.subtitle = element_text(face = "bold"),
#     axis.title = element_text(face = "bold"),
#     axis.text = element_text(face = "bold"),
#     strip.text = element_text(face = "bold"),
#     #strip.text.y = element_blank(),
#     legend.text = element_text(face = "bold"),
#     legend.title = element_text(face = "bold"),
#     text = element_text(size = 22)
#   )
# ww_plot = ggplot(
#   ww_df %>%
#     mutate(
#       period = case_when(
#         period == "Fit" ~ "Training",
#         .default = period
#       ),
#       period = factor(
#         period,
#         levels = c("Tuning", "Training", "Eval")
#       )
#     ),
#   aes(
#     x = date,
#     y = log_conc,
#     color = county
#   )
# ) +
#   geom_rect(
#     data = period_rects,
#     aes(
#       xmin = xmin,
#       xmax = xmax,
#       fill = period
#     ),
#     ymin = -Inf,
#     ymax = Inf,
#     alpha = 0.30,
#     inherit.aes = FALSE
#   ) +
#   geom_vline(
#     xintercept = as.numeric(as.Date("2023-10-29")),
#     linetype = "dashed"
#   ) +
#   geom_vline(
#     xintercept = as.numeric(as.Date("2024-05-11")),
#     linetype = "dashed"
#   ) +
#   geom_line() +
#   geom_point() +
#   scale_color_manual(
#     breaks = c("Orange", "San Diego", "San Francisco", "California"),
#     values = c("goldenrod2", "indianred2", "steelblue2", "mediumpurple2")
#   ) +
#   scale_fill_manual(
#     values = c(
#       "Tuning"   = "grey85",
#       "Training" = "lightskyblue1",
#       "Eval"     = "moccasin"
#     ),
#     name = "Period"
#   ) +
#   scale_y_continuous(labels = label_number()) +
#   scale_x_date(
#     limits = as.Date(c("2023-07-08", "2024-08-03")),
#     breaks = seq(
#       from = as.Date("2023-07-08"),
#       to   = as.Date("2024-08-03"),
#       by   = "2 weeks"
#     ),
#     date_labels = "%b %d, %Y"
#   ) +
#   labs(
#     title = "Log Concentration (Spline Interpolation for Missing Days)",
#     x = "Date",
#     y = "Log Conc.",
#     color = "Period"
#   ) +
#   theme_bw() +
#   theme(
#     axis.text.x = element_text(angle = 45, hjust=1),
#     #plot.background = element_rect(fill = "whitesmoke"),
#     strip.background = element_blank(),
#     panel.border = element_rect(colour = "black", fill = NA),
#     plot.title = element_text(face = "bold"),
#     plot.subtitle = element_text(face = "bold"),
#     axis.title = element_text(face = "bold"),
#     axis.text = element_text(face = "bold"),
#     strip.text = element_text(face = "bold"),
#     #strip.text.y = element_blank(),
#     legend.text = element_text(face = "bold"),
#     legend.title = element_text(face = "bold"),
#     text = element_text(size = 22)
#   )
# hosp_plot / ww_plot +
#   plot_layout(
#     guides = "collect",
#     axes = "collect",
#     axis_titles = "collect"
#   ) &
#   theme(
#     legend.position = "bottom"
#   )


hosp_daily = hosp_df %>%
  mutate(date = as.Date(date)) %>%
  select(county, date, y = hospitalized_covid_patients, period, obstime = obstimes_hosp)
ww_daily = ww_df %>%
  mutate(date = as.Date(date)) %>%
  select(county, date, x = log_conc, period)
panel = hosp_daily %>%
  left_join(ww_daily, by = c("county", "date"), suffix = c("_hosp", "_ww")) %>%
  arrange(county, date)


## Multivariate ARIMA ----------------------------------------------------------
run_normal_model = function(data,
                             seed = 2025,
                             iter = 1500,
                             warmup = 750,
                             thin = 10,
                             refresh = 0,
                             adapt_delta = 0.99) {
  normal_model = brm(bf(x ~ s(obstime)), 
                      data = data, family = gaussian(),
                     cores = 1, chains = 1, seed = seed, 
                      iter = iter, warmup = warmup, 
                      thin = thin, refresh = refresh, 
                      control = list(adapt_delta = adapt_delta))
  return(normal_model)
}
interpolate_ww = function(full_panel) {
  subset_panel = full_panel %>%
    filter(
      !is.na(x)
    )
  fit = run_normal_model(subset_panel)
  
  newdata = full_panel %>%
    select(obstime)
  
  epred = posterior_epred(fit, newdata = newdata)
  
  pred_df = full_panel %>%
    mutate(
      spline_x = colMeans(epred),
    )
  
  pred_df
}
fit_and_forecast = function(
    y, 
    xreg, 
    future_xreg, 
    h,
    levels
){
  fit = auto.arima(y = y, xreg = xreg)
  fc = forecast(
    fit,
    xreg = future_xreg,
    h = h,
    level = levels
  )
  return(
    list(fc = fc, order = arimaorder(fit))
  )
}
extract_quantiles = function(fc, model_name, future_dates, county_name) {
  stopifnot(length(future_dates) == nrow(fc$lower))
  
  k = ncol(fc$lower)
  h = nrow(fc$lower)
  
  lower_tbl = as_tibble(fc$lower) %>% mutate(bound = 0)
  upper_tbl = as_tibble(fc$upper) %>% mutate(bound = 1)
  
  wide = bind_rows(lower_tbl, upper_tbl) %>%
    mutate(date = rep(future_dates, times = 2))
  
  long = wide %>%
    pivot_longer(
      cols = -c(bound, date),
      names_to = "quantile_interval_name",
      values_to = "forecast"
    ) %>%
    mutate(
      quantile_interval_name = str_remove(quantile_interval_name, "%") %>% as.numeric() / 100,
      quantile_level = abs(bound - (1 - quantile_interval_name)/2),
      model = model_name,
      county = county_name
    ) %>%
    select(county, date, forecast, quantile_level, model)
  
  med = tibble(
    county = county_name,
    date = future_dates,
    forecast = as.numeric(fc$mean),
    quantile_level = 0.5,
    model = model_name
  )
  
  bind_rows(long, med)
}

produce_forecasts_single_lag_daily = function(
    panel_df,
    county_name,
    forecast_date,
    lag_days = 14,
    horizon_days = 14,
    levels = seq(1, 99, by = 1)
) {
  df_c = panel_df %>%
    filter(county == county_name) %>%
    arrange(date)
  
  train = df_c %>%
    filter(date <= forecast_date) %>%
    mutate(x_lag = lag(x, n = lag_days)) %>%
    drop_na(y, x_lag)
  
  future_dates = seq(forecast_date + 1, by = "day", length.out = horizon_days)
  
  future_x = df_c %>%
    mutate(reg_date = date) %>%
    filter(reg_date %in% (future_dates - lag_days)) %>%
    arrange(reg_date) %>%
    pull(x)
  
  if (length(future_x) != horizon_days || anyNA(future_x)) {
    return(tibble())
  }
  
  fc_nat = fit_and_forecast(
    y = train$y,
    xreg = matrix(train$x_lag, ncol = 1),
    future_xreg = matrix(future_x, ncol = 1),
    h = horizon_days,
    levels = levels
  )
  
  train_log = train %>% filter(y > 0)
  fc_log = fit_and_forecast(
    y = log(train_log$y),
    xreg = matrix(train_log$x_lag, ncol = 1),
    future_xreg = matrix(future_x, ncol = 1),
    h = horizon_days,
    levels = levels
  )
  
  nat_forecasts = extract_quantiles(
    fc = fc_nat$fc,
    model_name = paste0("nat-scale-ARIMAX-", lag_days, "-day-lag"),
    future_dates = future_dates,
    county_name = county_name
  ) %>%
    mutate(
      order = toString(paste0(names(fc_nat$order), "=", fc_nat$order))
    )
  
  log_forecasts = extract_quantiles(
    fc = fc_log$fc,
    model_name = paste0("log-scale-ARIMAX-", lag_days, "-day-lag"),
    future_dates = future_dates,
    county_name = county_name
  ) %>%
    mutate(forecast = exp(forecast)) %>%
    mutate(
      order = toString(paste0(names(fc_log$order), "=", fc_log$order))
    )
  
  bind_rows(log_forecasts, nat_forecasts) %>%
    rename(forecast_date = date) %>%
    mutate(
      training_forecast_date = forecast_date,
      forecast_horizon = as.integer(forecast_date - forecast_date[1]) + 1
    )
}

produce_forecasts_double_lag_daily = function(
    panel_df,
    county_name,
    forecast_date,
    lag1_days = 14,
    lag2_days = 21,
    horizon_days = 14,
    levels = seq(1, 99, by = 1)
) {
  df_c = panel_df %>%
    filter(county == county_name) %>%
    arrange(date)
  
  train = df_c %>%
    filter(date <= forecast_date) %>%
    mutate(
      x_lag1 = lag(x, n = lag1_days),
      x_lag2 = lag(x, n = lag2_days)
    ) %>%
    drop_na(y, x_lag1, x_lag2)
  
  future_dates = seq(forecast_date + 1, by = "day", length.out = horizon_days)
  future_reg = tibble(forecast_date = future_dates) %>%
    mutate(
      date_lag1 = forecast_date - lag1_days,
      date_lag2 = forecast_date - lag2_days
    ) %>%
    left_join(df_c %>% select(date, x_lag1_val = x),
              by = c("date_lag1" = "date")) %>%
    left_join(df_c %>% select(date, x_lag2_val = x),
              by = c("date_lag2" = "date")) %>%
    arrange(forecast_date) %>%
    select(x_lag1_val, x_lag2_val)
  
  if (anyNA(future_reg$x_lag1_val) || anyNA(future_reg$x_lag2_val)) {
    return(tibble())
  }
  
  X_train = train %>% select(x_lag1, x_lag2) %>% as.matrix() %>% unname()
  X_fut = future_reg %>% as.matrix() %>% unname()
  
  fc_nat = fit_and_forecast(
    y = train$y,
    xreg = X_train,
    future_xreg = X_fut,
    h = horizon_days,
    levels = levels
  )
  
  train_log = train %>% filter(y > 0)
  X_train_log = train_log %>% select(x_lag1, x_lag2) %>% as.matrix() %>% unname()
  
  fc_log = fit_and_forecast(
    y = log(train_log$y),
    xreg = X_train_log,
    future_xreg = X_fut,
    h = horizon_days,
    levels = levels
  )
  
  nat_forecasts = extract_quantiles(
    fc = fc_nat$fc,
    model_name = paste0("nat-scale-ARIMAX-", lag2_days, "-and-", lag1_days, "-day-lag"),
    future_dates = future_dates,
    county_name = county_name
  ) %>%
    mutate(
      order = toString(paste0(names(fc_nat$order), "=", fc_nat$order))
    )
  
  log_forecasts = extract_quantiles(
    fc = fc_log$fc,
    model_name = paste0("log-scale-ARIMAX-", lag2_days, "-and-", lag1_days, "-day-lag"),
    future_dates = future_dates,
    county_name = county_name
  ) %>%
    mutate(forecast = exp(forecast)) %>%
    mutate(
      order = toString(paste0(names(fc_log$order), "=", fc_log$order))
    )
  
  bind_rows(log_forecasts, nat_forecasts) %>%
    rename(forecast_date = date) %>%
    mutate(
      training_forecast_date = forecast_date,
      forecast_horizon = as.integer(forecast_date - forecast_date[1]) + 1
    )
}




## Main 
# Picking best lag
counties = sort(unique(panel$county))
tuning_panel = panel %>%
  filter(
    period_hosp == "Tuning"
  )
tuning_start = min(tuning_panel$date)
tuning_end = max(tuning_panel$date)
tuning_origin_dates = seq(
  tuning_start + 21 + (8*7),
  tuning_end - 14,
  by = "7 days"
)
levels = c(50, 80, 95)
tuning_tasks = crossing(cty = counties, fd = tuning_origin_dates)
all_forecasts = furrr::future_pmap_dfr(
  list(tuning_tasks$cty, tuning_tasks$fd),
  function(cty, fd) {
    subset_panel = panel %>%
      filter(county == cty, date <= fd)
    interp_panel = interpolate_ww(subset_panel)
    panel_updated = panel %>%
      left_join(
        interp_panel %>% select(county, date, spline_x),
        by = c("county", "date")
      ) %>%
      mutate(x = coalesce(spline_x, x))
    dplyr::bind_rows(
      produce_forecasts_single_lag_daily(
        panel_df = panel_updated,
        county_name = cty,
        forecast_date = fd,
        lag_days = 14,
        horizon_days = 14,
        levels = levels
      ),
      produce_forecasts_single_lag_daily(
        panel_df = panel_updated,
        county_name = cty,
        forecast_date = fd,
        lag_days = 21,
        horizon_days = 14,
        levels = levels
      ),
      produce_forecasts_double_lag_daily(
        panel_df = panel_updated,
        county_name = cty,
        forecast_date = fd,
        lag1_days = 14,
        lag2_days = 21,
        horizon_days = 14,
        levels = levels
      )
    )
  },
  .options = furrr::furrr_options(seed = TRUE, scheduling = 1)
)
ranked_tbl = all_forecasts %>%
  left_join(
    tuning_panel %>%
      select(county, date, y), 
    by = c("county", "forecast_date" = "date")
  ) %>%
  filter(
    forecast_horizon %in% c(7,14)
  ) %>%
  select(
    date = forecast_date, county, forecast_horizon, model, quantile_level, predicted = forecast, observed = y
  ) %>%
  as_forecast_quantile(
    forecast_unit = c(
      "date", "county", "forecast_horizon", "model"
    )
  ) %>%
  score() %>%
  group_by(forecast_horizon, model, county) %>%
  summarise(
    average_wis = mean(wis, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(forecast_horizon, county) %>%
  mutate(
    rank_wis = rank(average_wis, ties.method = "min"),
    is_win   = rank_wis == 1,
    is_top3  = rank_wis <= 3
  ) %>%
  ungroup()
consistency_tbl = ranked_tbl %>%
  mutate(
    pairs = case_when(
      model %in% c("log-scale-ARIMAX-14-day-lag", "nat-scale-ARIMAX-14-day-lag") ~ "ARIMAX-14-day-lag",
      model %in% c("log-scale-ARIMAX-21-day-lag", "nat-scale-ARIMAX-21-day-lag") ~ "ARIMAX-21-day-lag",
      model %in% c("log-scale-ARIMAX-21-and-14-day-lag", "nat-scale-ARIMAX-21-and-14-day-lag") ~ "ARIMAX-21-and-14-day-lag"
    )
  ) %>%
  group_by(pairs) %>%
  summarise(
    n_panels = n(),
    mean_wis = mean(average_wis, na.rm = TRUE),
    sd_wis = sd(average_wis, na.rm = TRUE),
    wins = sum(is_win,  na.rm = TRUE),
    top3 = sum(is_top3, na.rm = TRUE),
    win_rate = wins / n_panels,
    top3_rate = top3 / n_panels,
    .groups = "drop"
  ) %>%
  arrange(mean_wis, desc(top3_rate), desc(win_rate))
top_models = consistency_tbl %>%
  slice_head(n = 1) %>%
  pull(pairs)


# Generating forecasts for all
panel = panel %>%
  filter(
    period_hosp != "Tuning"
  ) %>%
  mutate(
    obstime = obstime - min(obstime) + 1
  )
counties = sort(unique(panel$county))

start_date = as.Date("2024-04-10")
end_date = as.Date("2024-07-24")

training_forecast_dates = seq(start_date, end_date, by = "7 days")
levels = c(50, 80, 95)

tasks = crossing(cty = counties, fd = training_forecast_dates)
all_forecasts = furrr::future_pmap_dfr(
  list(tasks$cty, tasks$fd),
  function(cty, fd) {
    subset_panel = panel %>%
      filter(county == cty, date <= fd)
    interp_panel = interpolate_ww(subset_panel)
    panel_updated = panel %>%
      left_join(
        interp_panel %>% select(county, date, spline_x),
        by = c("county", "date")
      ) %>%
      mutate(x = coalesce(spline_x, x))
    dplyr::bind_rows(
      produce_forecasts_single_lag_daily(
        panel_df = panel_updated,
        county_name = cty,
        forecast_date = fd,
        lag_days = 14,
        horizon_days = 14,
        levels = levels
      ),
      produce_forecasts_single_lag_daily(
        panel_df = panel_updated,
        county_name = cty,
        forecast_date = fd,
        lag_days = 21,
        horizon_days = 14,
        levels = levels
      ),
      produce_forecasts_double_lag_daily(
        panel_df = panel_updated,
        county_name = cty,
        forecast_date = fd,
        lag1_days = 14,
        lag2_days = 21,
        horizon_days = 14,
        levels = levels
      )
    )
  },
  .options = furrr::furrr_options(seed = TRUE, scheduling = 1)
) %>% 
  filter(str_detect(model, top_models))


write_csv(
  all_forecasts,
  here(
    "results/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
    "arimax-fc-alt.csv"
  )
)
