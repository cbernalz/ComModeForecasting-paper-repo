library(tidyverse)
library(ggh4x)
library(patchwork)
library(here)
library(scoringutils)
library(formattable)


## Data
county_hosp_df = read_csv(
  here(
    "data/rtf-covid-19-ca/hosp-prev/required-reporting-period/",
    "prepped-hosp-data.csv"
  )
)
forecast_dates_inter = seq(
  from = as.Date("2023-07-12"), 
  to = as.Date("2023-09-27"), 
  by = "7 days"
)
subset_hosp_df = county_hosp_df %>%
  filter(
    date %in% forecast_dates_inter
  ) %>%
  select(
    date, hospitalized_covid_patients, county
  )

## Loading Results
forecast_obj = read_csv(
  here(
    "results/rtf-covid-19-ca/hosp-prev/required-reporting-period/final-forecast-obj.csv"
  )
) %>%
  mutate(
    quantile_level = round(quantile_level, 6)
  ) %>%
  filter(
    !(model %in% c("log-scale-nnetar", "nat-scale-nnetar"))
  )


## Creating Score Object
interval_coverage_80 = purrr::partial(
  scoringutils::interval_coverage,
  interval_range = 80
)
forecast_obj %>%
  count(forecast_date, county, forecast_horizon, model, quantile_level, name = "n") %>%
  filter(n > 1) %>%
  arrange(desc(n))
raw_forecast_obj = forecast_obj %>%
  select(
    date = forecast_date, county, forecast_horizon, model, quantile_level, predicted = forecast
  ) %>%
  left_join(
    subset_hosp_df, 
    by = c("county", "date")
  ) %>%
  mutate(
    observed = hospitalized_covid_patients
  ) %>%
  select(
    -hospitalized_covid_patients
  ) %>%
  as_forecast_quantile(
    forecast_unit = c(
      "date", "county", "forecast_horizon", "model"
    )
  ) 
metrics = get_metrics(raw_forecast_obj)
metrics$interval_coverage_80 = interval_coverage_80
raw_scores = raw_forecast_obj %>%
  score(metrics = metrics)


## Full Score Table
wis_tbl = raw_scores %>%
  group_by(forecast_horizon, model, county) %>%
  summarise(
    average_wis = mean(wis, na.rm = TRUE),
    interval_coverage_80 = mean(interval_coverage_80),
    .groups = "drop"
  )
re_tbl = forecast_obj %>%
  mutate(
    date = as.Date(forecast_date)
  ) %>%
  filter(quantile_level == 0.5) %>%
  select(
    forecast_horizon,
    county,
    model,
    date,
    median_forecast = forecast
  ) %>%
  group_by(date, county, model, forecast_horizon) %>%
  summarise(
    median_forecast = mean(median_forecast, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    subset_hosp_df %>%
      transmute(
        county,
        date = as.Date(date),
        actual_hosp = hospitalized_covid_patients
      ) %>%
      group_by(county, date) %>%
      summarise(actual_hosp = first(actual_hosp), .groups = "drop"),
    by = c("county", "date")
  ) %>%
  mutate(
    relative_error = (median_forecast - actual_hosp) / actual_hosp
  ) %>%
  group_by(forecast_horizon, model, county) %>%
  summarise(
    average_relative_error = mean(relative_error, na.rm = TRUE),
    .groups = "drop"
  )
summary_tbl = wis_tbl %>%
  full_join(re_tbl, by = c("forecast_horizon", "model", "county")) %>%
  mutate(
    average_wis = round(average_wis, 3),
    average_relative_error = round(average_relative_error, 3)
  ) 


## Plotting Scores
plot_df = summary_tbl %>%
  mutate(
    forecast_horizon = case_when(
      forecast_horizon == 7  ~ "One-week ahead forecast",
      forecast_horizon == 14 ~ "Two-week ahead forecast",
      TRUE ~ as.character(forecast_horizon)
    ),
    model = factor(
      model,
      levels = rev(c(
        "log-scale-ARIMA", "log-scale-Holt", "log-scale-rw",
        "nat-scale-ARIMA", "nat-scale-Holt", "nat-scale-rw",
        "EIHR-h", "EIHR-h-ww",
        "log-scale-ARIMAX-2-week-lag", "nat-scale-ARIMAX-2-week-lag",
        "ens-baseline", "ens-ARIMAX-w-baseline", "ens-EIHR-h-ww-w-baseline", "ens-all"
      ))
    ) 
  )
avg_wis_plot = ggplot(
    plot_df, 
    aes(
    x = model,
    y = average_wis
  )) +
  geom_point(size = 3) +
  geom_point(
    data =  plot_df %>%
      group_by(county, forecast_horizon) %>%
      slice_min(order_by = average_wis, n = 1, with_ties = FALSE) %>%
      ungroup(),
    aes(
      x = model, 
      y = average_wis,
    ),
    color = "dodgerblue",
    size = 3
  ) +
  coord_flip() +
  facet_grid(forecast_horizon ~ county, scales = "free") +
  labs(
    title = "Average WIS by Model",
    x = "Model",
    y = "Average WIS"
  ) +
  theme_bw() +
  theme(
    panel.grid.minor = element_blank(),
    strip.background = element_blank(),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    panel.spacing.x = unit(0.75, "cm"),
    text = element_text(size = 22)
  )
rel_error_plot = ggplot(
  plot_df,
  aes(
    x = model,
    y = average_relative_error
  )) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  facet_grid(forecast_horizon ~ county, scales = "free") +
  geom_point(size = 3) +
  geom_point(
    data = plot_df %>%
      group_by(county, forecast_horizon) %>%
      slice_min(
        order_by = abs(average_relative_error),
        n = 1,
        with_ties = FALSE
      ) %>%
      ungroup(),
    aes(
      x = model, 
      y = average_relative_error,
    ),
    color = "dodgerblue",
    size = 3
  ) +
  coord_flip() +
  facet_grid(forecast_horizon ~ county, scales = "free") +
  labs(
    title = "Average Relative Error by Model",
    x = "Model",
    y = "Relative Error"
  ) +
  theme_bw()+
  theme(
    panel.grid.minor = element_blank(),
    strip.background = element_blank(),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    panel.spacing.x = unit(0.75, "cm"),
    text = element_text(size = 22)
  )
interval_coverage_plot = ggplot(
  plot_df,
  aes(
    y = model,
    x = interval_coverage_80 * 100
  )) +
  geom_point(size = 3) +
  geom_vline(
    xintercept = 80,
    linetype = "dashed",
    color = "black"
  ) +
  facet_grid(forecast_horizon ~ county, scales = "free") +
  labs(
    title = "Empirical Coverage of the 80% Prediction Interval by Model",
    y = "Model",
    x = "Empirical Coverage"
  ) +
  theme_bw()  +
  theme(
    panel.grid.minor = element_blank(),
    strip.background = element_blank(),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    panel.spacing.x = unit(0.75, "cm"),
    text = element_text(size = 22)
  )

## Consitency Table
ranked_tbl = summary_tbl %>%
  group_by(county, forecast_horizon) %>%
  mutate(rank = rank(average_wis, ties.method = "min")) %>%
  group_by(model) %>%
  summarise(
    avg_rank = mean(rank),
    wins = sum(rank == 1)
  ) %>%
  arrange(avg_rank, desc(wins))
top_models = ranked_tbl %>%
  slice_head(n = 5) %>%
  pull(model)
consitatnt_table = summary_tbl %>%
  filter(
    model %in% top_models
  ) %>%
  arrange(
    forecast_horizon, county
  )
ours_table = summary_tbl %>%
  filter(
    model %in% c("EIHR-h-ww", "EIHR-h")
  ) %>%
  arrange(
    forecast_horizon, county
  )


## Forecast Plot
models_of_int = c(
  "EIHR-h-ww", "log-scale-ARIMAX-2-week-lag", "log-scale-ARIMA"
)
quant_prepped_forecast_obj = forecast_obj %>%
  filter(
    model %in% models_of_int[c(1,2,3)]
  ) %>%
  select(county, model, forecast_horizon, forecast_date, quantile_level, forecast) %>%
  pivot_wider(
    names_from = quantile_level,
    values_from = forecast,
    names_prefix = "q_"
  ) %>%
  transmute(
    county, model, forecast_horizon, forecast_date,
    lower_95th = q_0.025,
    lower_80th = q_0.1,
    lower_50th = q_0.25,
    median     = q_0.5,
    upper_50th = q_0.75,
    upper_80th = q_0.9,
    upper_95th = q_0.975
  )
dodge_w = 3.5
rtf_main_plot = ggplot(
  quant_prepped_forecast_obj %>%
    mutate(
      forecast_horizon = case_when(
        forecast_horizon == 7  ~ "One-week ahead forecast",
        forecast_horizon == 14 ~ "Two-week ahead forecast",
        TRUE ~ as.character(forecast_horizon)
      ),
      model = factor(model, levels = models_of_int)
    ),
  aes(x = forecast_date)
) +
  geom_pointrange(
    aes(y = median, ymin = lower_95th, ymax = upper_95th, colour = model),
    position = position_dodge(width = dodge_w),
    linewidth = 0.5,
    size = 0.5
  ) +
  geom_pointrange(
    aes(y = median, ymin = lower_80th, ymax = upper_80th, colour = model),
    position = position_dodge(width = dodge_w),
    linewidth = 1.25,
    size = 0.5
  ) +
  geom_pointrange(
    aes(y = median, ymin = lower_50th, ymax = upper_50th, colour = model),
    position = position_dodge(width = dodge_w),
    linewidth = 2.0,
    size = 0.5
  ) +
  geom_point(
    data = subset_hosp_df,
    aes(x = date, y = hospitalized_covid_patients, color = "Observed"),
    inherit.aes = FALSE,
    shape = 18,
    size = 3.5
  ) +
  scale_x_date(
    date_labels = "%b %d, %Y",
    breaks = forecast_dates_inter,
    minor_breaks = NULL
  ) +
  scale_color_manual(
    values = setNames(
      c("#2CA02C", "#1F77B4", "#FF7F0E", "black"),
      c(models_of_int[1], models_of_int[2], models_of_int[3], "Observed")
    )
  ) +
  labs(
    title = "Retrospective Forecasting Analysis ",
    color = "Model",
    x = "Target date",
    y = "Hospital Beds"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    strip.background = element_blank(),
    text = element_text(size = 22),
    legend.key.spacing.x = unit(1, "cm") 
  ) +
  facet_grid(
    county ~ forecast_horizon,
    scales = "free_y"
  )


## Relative WIS
baseline_tbl = summary_tbl %>%
  filter(model == "ens-baseline") %>%
  select(forecast_horizon, county, old_score = average_wis)
new_tbl = summary_tbl %>%
  filter(str_detect(model, "ens-"), model != "ens-baseline") %>%
  mutate(
    ensemble_base = case_when(
      str_detect(model, "ARIMAX") ~ "ARIMAX",
      str_detect(model, "EIHR-h-ww") ~ "EIHR-h-ww",
      str_detect(model, "all") ~ "Both"
    )
  ) %>%
  select(forecast_horizon, county, ensemble_base, new_score = average_wis)
comparison_tbl = new_tbl %>%
  left_join(
    baseline_tbl,
    by = c("forecast_horizon", "county")
  )
relative_wis_summary = comparison_tbl %>%
  mutate(
    improvement = new_score - old_score,
    improvement_pct = 100 * (new_score - old_score) / old_score
  )
relative_wis_plot = relative_wis_summary %>%
  mutate(
    forecast_horizon = factor(
      forecast_horizon,
      levels = c(7, 14),
      labels = c("One-week Ahead", "Two-week Ahead")
    ),
    ensemble_base = factor(
      ensemble_base, 
      levels = c("Both", "EIHR-h-ww", "ARIMAX"))
  ) %>%
  ggplot(aes(
    x = improvement_pct,
    y = ensemble_base,
    fill = county
  )) +
  geom_vline(
    xintercept = 0, 
    #linetype = "dashed", 
    linewidth = 0.8
  ) +
  geom_col(
    position = position_dodge(width = 0.25), 
    width = 0.5,
    fill = "dodgerblue",
    alpha = 0.4,
    color = "black"
  ) +
  facet_grid(forecast_horizon ~ county) +
  scale_x_continuous(labels = function(x) paste0(x, "%")) +
  # scale_fill_manual(
  #   breaks = c("Orange", "San Diego", "San Francisco"),
  #   values = c("goldenrod2", "indianred2", "steelblue2")
  # ) +
  labs(
    title = "Percent Change in WIS from Baseline Ensemble",
    subtitle = "Baseline only includes hospitalization only models.",
    x = "Relative WIS Change (%)",
    y = "Additional Model Included in Baseline Ensemble",
  ) +
  theme_bw() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    strip.background = element_blank(),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    panel.spacing.x = unit(0.75, "cm"),
    text = element_text(size = 22),
    axis.title.y = element_text(margin = margin(t = 0, r = 15, b = 0, l = 0))
  )



## Main Text
consitatnt_table
rtf_main_plot
avg_wis_plot + relative_wis_plot +
  plot_layout(
    widths = c(0.5,1)
  )

## Supplements
ours_table
rel_error_plot
interval_coverage_plot


## Looking at EIHR-h-ww and log-scale-ARIMAX-3-week-lag WIS
scores_temp = forecast_obj %>% 
  filter(
    model %in% c("EIHR-h-ww", "log-scale-ARIMAX-3-week-lag")
  ) %>%
  select(
    date = forecast_date, county, forecast_horizon, model, quantile_level, predicted = forecast
  ) %>%
  left_join(
    subset_hosp_df, 
    by = c("county", "date")
  ) %>%
  mutate(
    observed = hospitalized_covid_patients
  ) %>%
  select(
    -hospitalized_covid_patients
  ) %>%
  as_forecast_quantile(
    forecast_unit = c(
      "date", "county", "forecast_horizon", "model"
    )
  ) %>%
  score() %>%
  select(
    date, county, forecast_horizon, model, wis
  )
  
ggplot(
  scores_temp,
  aes(
    x = date,
    y = wis,
    color = model
  )
) +
  geom_line() +
  geom_point() +
  scale_color_manual(
    values = setNames(
      c("green", "red"),
      c("EIHR-h-ww", "log-scale-ARIMAX-3-week-lag")
    )
  ) +
  scale_x_date(
    date_labels = "%b %d, %Y",
    breaks = forecast_dates_inter,
    minor_breaks = NULL
  ) +
  facet_grid(
    county ~ forecast_horizon,
    scales = "free_y"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.background = element_blank(),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    text = element_text(size = 22)
  ) 
scores_temp %>%
  group_by(forecast_horizon, county, model) %>%
  summarise(
    average_wis = round(mean(wis),3)
  ) %>%
  arrange(forecast_horizon, county) %>%
  formattable()


# 
# 
# 
# ggplot(
#   quant_prepped_forecast_obj %>% 
#     filter(forecast_horizon != 28) %>%
#     mutate(
#       forecast_horizon = case_when(
#         forecast_horizon == 7 ~ "One-week ahead forecast",
#         forecast_horizon == 14 ~ "Two-week ahead forecast",
#         forecast_horizon == 28 ~ "Four-week ahead forecast"
#       ),
#       model = factor(
#         model,
#         levels = c("EIHR-h-ww", "EIHR-h")
#       )
#     ),
#   aes(
#     x = forecast_date_w_horizon
#   )
# ) +
#   geom_pointrange(
#     aes(
#       y = median,
#       ymin = lower_95th,
#       ymax = upper_95th,
#       colour = model
#     ),
#     position = position_dodge(width = 2.75),
#     linewidth = 0.5,
#     size = 0.5
#   ) +
#   geom_pointrange(
#     aes(
#       y = median,
#       ymin = lower_80th,
#       ymax = upper_80th,
#       colour = model
#     ),
#     position = position_dodge(width = 2.75),
#     linewidth = 1.25,
#     size = 0.5,
#     stroke = 0.5
#   ) +
#   geom_pointrange(
#     aes(
#       y = median,
#       ymin = lower_50th,
#       ymax = upper_50th,
#       colour = model
#     ),
#     position = position_dodge(width = 2.75),
#     linewidth = 2,
#     size = 0.5
#   ) +
#   geom_point(
#     data = subset_hosp_df,
#     aes(
#       x = date, 
#       y = actual_hosp,
#       color = "Obs Hospital Beds"
#     ),
#     shape = 18,
#     #size = 3.5,
#     size = 3.5
#   ) +
#   scale_color_manual(
#     breaks = c("EIHR-h-ww", "EIHR-h", "Obs Hospital Beds"),
#     values = c("dodgerblue", "salmon", "black")
#   ) +
#   scale_x_date(
#     date_labels = "%b %d, %Y",
#     breaks = forecast_dates_inter,
#     minor_breaks = NULL
#   ) +
#   #coord_cartesian(ylim = c(0,500)) +
#   labs(
#     title = "Retrospective Forecasting Analysis",
#     #subtitle = "Vertical bar size correspond to 50th, 80th, and 95th prediction intervals.",
#     color = "Model",
#     x = "Date", 
#     y = "Hosptial Beds"
#   ) +
#   theme_bw() +
#   theme(
#     axis.text.x = element_text(angle = 45, hjust = 1),
#     legend.position = "bottom"
#   ) +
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
#   ) +
#   facet_grid(
#     #forecast_horizon ~ county,
#     county ~ forecast_horizon,
#     scales = "free_y",
#     #independent = "y"
#   )
# retro_forecast_anal_plot

# 
# 
# ## EIHR-h vs EIHR-h-ww scores table and plot
# res_scores = prepped_forecast_obj %>%
#   ungroup() %>%
#   mutate(
#     predicted = pp_samples,
#     date = forecast_date_w_horizon,
#     sample_id = draw
#   ) %>%
#   select(
#     date, model, county, forecast_horizon, sample_id, predicted
#   ) %>%
#   left_join(
#     subset_hosp_df,
#     by = c("date", "county")
#   ) %>%
#   mutate(observed = actual_hosp) %>%
#   select(-actual_hosp) %>%
#   as_forecast_sample(
#     forecast_unit = c(
#       "date", "model", "county", "forecast_horizon"
#     )
#   ) %>%
#   score()
# long_res_scores = res_scores %>%
#   pivot_longer(
#     -c(date, model, county, forecast_horizon),
#     names_to = "metric",
#     values_to = "value"
#   ) %>%
#   filter(
#     metric == "crps"
#   )
# retro_forecast_anal_eval_plot = ggplot(
#   long_res_scores %>% 
#     filter(forecast_horizon != 28) %>%
#     mutate(
#       forecast_horizon = case_when(
#         forecast_horizon == 7 ~ "One-week ahead forecast",
#         forecast_horizon == 14 ~ "Two-week ahead forecast",
#         forecast_horizon == 28 ~ "Four-week ahead forecast"
#       )
#     )
# ) +
#   geom_line(
#     aes(
#       x = date,
#       y = value,
#       colour = model
#     )
#   ) +
#   geom_point(
#     aes(
#       x = date,
#       y = value,
#       colour = model,
#       shape = model
#     ),
#     size = 2.5
#   ) +
#   scale_x_date(
#     date_labels = "%b %d, %Y",
#     breaks = as.Date(subset_hosp_df$date)
#   ) +
#   scale_shape_manual(
#     breaks = c("EIHR-h-ww", "EIHR-h"),
#     values = c(15, 16)
#   ) +
#   scale_color_manual(
#     breaks = c("EIHR-h-ww", "EIHR-h"),
#     values = c("dodgerblue", "salmon")
#   ) +
#   labs(
#     title = "Continuous Ranked Probability Scores for Retrospective Forecast Analysis",
#     #subtitle = "Y-axis are all on differnt scales fore visibility.",
#     color = "Model",
#     shape = "Model",
#     y = "Metric",
#     x = "Date"
#   ) +
#   theme_bw() +
#   theme(
#     axis.text.x = element_text(angle = 45, hjust=1),
#     plot.background = element_rect(fill = "whitesmoke"),
#     strip.background = element_blank(),
#     panel.border = element_rect(colour = "black", fill = NA),
#     plot.title = element_text(face = "bold"),
#     plot.subtitle = element_text(face = "bold"),
#     axis.title = element_text(face = "bold"),
#     axis.text = element_text(face = "bold"),
#     strip.text = element_text(face = "bold"),
#     legend.text = element_text(face = "bold"),
#     legend.title = element_text(face = "bold"),
#     legend.position = "bottom"
#   ) +
#   facet_grid2(
#     #forecast_horizon~county,
#     county ~ forecast_horizon,
#     independent = "y",
#     scales = "free_y"
#   )
# retro_forecast_anal_eval_plot
# 
# # Relative score
# prepped_forecast_obj %>%
#   ungroup() %>%
#   mutate(
#     predicted = pp_samples,
#     date = forecast_date_w_horizon,
#     sample_id = draw
#   ) %>%
#   select(
#     date, model, county, forecast_horizon, sample_id, predicted
#   ) %>%
#   group_by(date, model,forecast_horizon, county) %>%
#   summarise(
#     median_forecast = median(predicted)
#   ) %>%
#   left_join(
#     subset_hosp_df,
#     by = c("date", "county")
#   ) %>%
#   mutate(
#     relative_error = (median_forecast - actual_hosp)/actual_hosp
#   ) %>%
#   group_by(forecast_horizon, model) %>%
#   summarise(
#     average_relative_error = round(mean(relative_error), 4)
#   ) %>%
#   formattable()
# 
# 
# 
# 
# 
# 
# 
# 
# 
# ## EIHR-h vs EIHR-h-ww vs CalCAT models
# model_comp_one_week_plot = ggplot(
#   comb_quant_forecast_obj %>% 
#     filter(
#       forecast_horizon == 7,
#     ) %>%
#     mutate(
#       forecast_horizon = case_when(
#         forecast_horizon == 7 ~ "One-week ahead forecast",
#         forecast_horizon == 14 ~ "Two-week ahead forecast",
#         forecast_horizon == 28 ~ "Four-week ahead forecast"
#       ),
#       model = factor(
#         model,
#         #levels = c("EIHR-h-ww", "EIHR-h", "ARIMA", "Holt", "nnetar")
#         levels = c("nat-scale-rw", "nat-scale-nnetar", "nat-scale-Holt", "nat-scale-ARIMA", 
#                    "log-scale-rw", "log-scale-nnetar", "log-scale-Holt", "log-scale-ARIMA", 
#                    "EIHR-h", "EIHR-h-ww")
#       )
#     ),
#   aes(
#     y = model
#   )
# ) +
#   geom_vline(
#     data = subset_hosp_df,
#     aes(
#       xintercept = actual_hosp,
#       color = "Obs Hospital Beds"
#     ),
#     size = 1.05,
#   ) +
#   geom_pointrange(
#     aes(
#       x = median,
#       xmin = lower_95th,
#       xmax = upper_95th,
#       #colour = model
#     ),
#     #position = position_dodge(width = 2.75),
#     linewidth = 0.5,
#     size = 0.5
#   ) +
#   geom_pointrange(
#     aes(
#       x = median,
#       xmin = lower_80th,
#       xmax = upper_80th,
#       #colour = model
#     ),
#     #position = position_dodge(width = 2.75),
#     linewidth = 1.25,
#     size = 0.5,
#     stroke = 0.5
#   ) +
#   geom_pointrange(
#     aes(
#       x = median,
#       xmin = lower_50th,
#       xmax = upper_50th,
#       #colour = model
#     ),
#     #position = position_dodge(width = 2.75),
#     linewidth = 2,
#     size = 0.5
#   ) +
#   # scale_color_manual(
#   #   breaks = c("UCIEIHR-ww", "UCIEIHR", "ARIMA", "Holt", "nnetar"),
#   #   values = c("dodgerblue", "salmon", "red4", "purple4", "green4")
#   # ) +
#   scale_color_manual(
#     breaks = c("Obs Hospital Beds"),
#     values = c("red")
#   ) +
#   labs(
#     title = "Retrospective Forecasting Analysis - CalCAT Model Comparison",
#     subtitle = "One-week Ahead Forecasts",
#     #subtitle = "Vertical bar size correspond to 50th, 80th, and 95th prediction intervals. One-week ahead forecasts.",
#     color = "Legend",
#     x = "Hospital Beds", 
#     y = "Model"
#   ) +
#   theme_bw() +
#   theme(
#     axis.text.x = element_text(angle = 45, hjust = 1),
#     legend.position = "bottom"
#   ) +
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
#   ) +
#   facet_grid(
#     #forecast_horizon ~ county,
#     date ~ county,
#     scales = "free_x",
#     #independent = "y"
#   )
# model_comp_one_week_plot
# 
# 
# model_comp_two_week_plot = ggplot(
#   comb_quant_forecast_obj %>% 
#     filter(
#       forecast_horizon == 14,
#     ) %>%
#     mutate(
#       forecast_horizon = case_when(
#         forecast_horizon == 7 ~ "One-week ahead forecast",
#         forecast_horizon == 14 ~ "Two-week ahead forecast",
#         forecast_horizon == 28 ~ "Four-week ahead forecast"
#       ),
#       model = factor(
#         model,
#         #levels = c("EIHR-h-ww", "EIHR-h", "ARIMA", "Holt", "nnetar")
#         levels = c("nat-scale-rw", "nat-scale-nnetar", "nat-scale-Holt", "nat-scale-ARIMA", 
#                    "log-scale-rw", "log-scale-nnetar", "log-scale-Holt", "log-scale-ARIMA", 
#                    "EIHR-h", "EIHR-h-ww")
#       )
#     ),
#   aes(
#     y = model
#   )
# ) +
#   geom_vline(
#     data = subset_hosp_df,
#     aes(
#       xintercept = actual_hosp,
#       color = "Obs Hospital Beds"
#     ),
#     size = 1.05,
#   ) +
#   geom_pointrange(
#     aes(
#       x = median,
#       xmin = lower_95th,
#       xmax = upper_95th,
#       #colour = model
#     ),
#     #position = position_dodge(width = 2.75),
#     linewidth = 0.5,
#     size = 0.5
#   ) +
#   geom_pointrange(
#     aes(
#       x = median,
#       xmin = lower_80th,
#       xmax = upper_80th,
#       #colour = model
#     ),
#     #position = position_dodge(width = 2.75),
#     linewidth = 1.25,
#     size = 0.5,
#     stroke = 0.5
#   ) +
#   geom_pointrange(
#     aes(
#       x = median,
#       xmin = lower_50th,
#       xmax = upper_50th,
#       #colour = model
#     ),
#     #position = position_dodge(width = 2.75),
#     linewidth = 2,
#     size = 0.5
#   ) +
#   # scale_color_manual(
#   #   breaks = c("UCIEIHR-ww", "UCIEIHR", "ARIMA", "Holt", "nnetar"),
#   #   values = c("dodgerblue", "salmon", "red4", "purple4", "green4")
#   # ) +
#   scale_color_manual(
#     breaks = c("Obs Hospital Beds"),
#     values = c("red")
#   ) +
#   labs(
#     title = "Retrospective Forecasting Analysis - CalCAT Model Comparison",
#     subtitle = "Two-week Ahead Forecasts",
#     #subtitle = "Vertical bar size correspond to 50th, 80th, and 95th prediction intervals. Two-week ahead forecasts.",
#     color = "Legend",
#     x = "Hospital Beds", 
#     y = "Model"
#   ) +
#   theme_bw() +
#   theme(
#     axis.text.x = element_text(angle = 45, hjust = 1),
#     legend.position = "bottom"
#   ) +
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
#   ) +
#   facet_grid(
#     #forecast_horizon ~ county,
#     date ~ county,
#     scales = "free_x",
#     #independent = "y"
#   )
# model_comp_two_week_plot
# 
# 
# ## EIHR-h vs EIHR-h-ww vs CalCAT models scores table
# res_scores = comb_quant_forecast_obj %>%
#   pivot_longer(
#     cols = starts_with("lower_") | starts_with("upper_") | starts_with("median"),
#     names_to = "quantile_name",
#     values_to = "predicted"
#   ) %>%
#   mutate(
#     quantile_level = case_when(
#       quantile_name == "lower_95th" ~ 0.025,
#       quantile_name == "lower_80th" ~ 0.10,
#       quantile_name == "lower_50th" ~ 0.25,
#       quantile_name == "median"     ~ 0.5,
#       quantile_name == "upper_50th" ~ 0.75,
#       quantile_name == "upper_80th" ~ 0.90,
#       quantile_name == "upper_95th" ~ 0.975,
#       TRUE ~ NA_real_
#     )
#   ) %>%
#   select(
#     c(county, forecast_horizon, model, date, quantile_level, predicted)
#   ) %>%
#   left_join(
#     subset_hosp_df, 
#     by = c("county", "date")
#   ) %>%
#   mutate(
#     observed = actual_hosp
#   ) %>%
#   select(
#     -actual_hosp
#   ) %>%
#   as_forecast_quantile(
#     forecast_unit = c(
#       "date", "forecast_horizon", "county", "model"
#     )
#   ) %>%
#   score()# %>%
# #select(
# #  date, forecast_horizon, county, model, wis
# #)
# avg_res_score = res_scores %>%
#   filter(forecast_horizon != 28) %>%
#   group_by(
#     forecast_horizon, model
#   ) %>%
#   summarise(
#     average_wis = mean(wis)
#   ) %>%
#   `colnames<-`(c("Forecast Horizon", "Model", "Average WIS")) %>%
#   ungroup() %>%
#   group_by(`Forecast Horizon`) %>%
#   mutate(
#     rank_wis = rank(`Average WIS`, ties.method = "first"),
#     is_best = rank_wis == 1,
#     is_second_best = rank_wis == 2
#   ) %>%
#   ungroup()
# formattable(
#   avg_res_score %>% select(-is_best, -is_second_best, -rank_wis),
#   list(
#     `Average WIS` = formatter(
#       "span",
#       style = ~ style(
#         background = ifelse(
#           avg_res_score$is_best, "lightgreen",
#           ifelse(avg_res_score$is_second_best, "lightblue", NA)
#         ),
#         color = "black",
#         font.weight = ifelse(
#           avg_res_score$is_best | avg_res_score$is_second_best,
#           "bold", "normal"
#         ),
#         padding = "2px 6px",
#         border.radius = "4px",
#         display = "inline-block"
#       )
#     ),
#     Model = formatter(
#       "span",
#       style = ~ style(
#         background = ifelse(
#           avg_res_score$is_best, "lightgreen",
#           ifelse(avg_res_score$is_second_best, "lightblue", NA)
#         ),
#         color = "black",
#         font.weight = ifelse(
#           avg_res_score$is_best | avg_res_score$is_second_best,
#           "bold", "normal"
#         ),
#         padding = "2px 6px",
#         border.radius = "4px",
#         display = "inline-block"
#       )
#     )
#   )
# )
# comb_quant_forecast_obj %>%
#   select(forecast_horizon, county, model, median, date) %>%
#   group_by(date, model,forecast_horizon, county) %>%
#   summarise(
#     median_forecast = median(median)
#   ) %>%
#   left_join(
#     subset_hosp_df,
#     by = c("date", "county")
#   ) %>%
#   mutate(
#     relative_error = (median_forecast - actual_hosp)/actual_hosp
#   ) %>%
#   group_by(forecast_horizon, model) %>%
#   summarise(
#     average_relative_error = round(mean(relative_error), 4)
#   ) %>%
#   filter(
#     forecast_horizon != 28
#   ) %>%
#   formattable()
# 
# 
# 
# 
# ## WIS Plot for Model Comp
# retro_forecast_anal_eval_all_models_plot = ggplot(
#   res_scores %>% 
#     filter(forecast_horizon != 28) %>%
#     mutate(
#       forecast_horizon = case_when(
#         forecast_horizon == 7 ~ "One-week ahead forecast",
#         forecast_horizon == 14 ~ "Two-week ahead forecast",
#         forecast_horizon == 28 ~ "Four-week ahead forecast"
#       )
#     )
# ) +
#   geom_line(
#     aes(
#       x = date,
#       y = wis,
#       colour = model
#     )
#   ) +
#   #geom_point(
#   #  aes(
#   #    x = date,
#   #    y = wis,
#   #    colour = model,
#   #    #shape = model
#   #  ),
#   #  size = 2.5
#   #) +
#   scale_x_date(
#     date_labels = "%b %d, %Y",
#     breaks = as.Date(subset_hosp_df$date)
#   ) +
#   #scale_shape_manual(
#   #  breaks = c("EIHR-h-ww", "EIHR-h", "ARIMA", "Holt", "nnetar"),
#   #  values = c(15, 16, 5, 6, 2)
#   #) +
#   #scale_color_manual(
#   #  breaks = c("EIHR-h-ww", "EIHR-h", "ARIMA", "Holt", "nnetar"),
#   #  values = c("dodgerblue", "salmon", "#009E73", "#F0E442", "#CC79A7")
#   #) +
#   labs(
#     title = "Weighted Interval Scores (WIS) for Retrospective Forecast Analysis",
#     #subtitle = "Y-axis are all on differnt scales fore visibility.",
#     color = "Model",
#     shape = "Model",
#     y = "Metric",
#     x = "Date"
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
#     legend.text = element_text(face = "bold"),
#     legend.title = element_text(face = "bold"),
#     legend.position = "bottom",
#     text = element_text(size = 22)
#   ) +
#   facet_grid2(
#     #forecast_horizon~county,
#     county ~ forecast_horizon,
#     #independent = "y",
#     scales = "free_y"
#   )
# retro_forecast_anal_eval_all_models_plot
