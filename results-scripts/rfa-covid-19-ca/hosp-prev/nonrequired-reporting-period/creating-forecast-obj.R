library(tidyverse)
library(here)




## Loading data
county_hosp_df = read_csv(
  here(
    "data/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
    "prepped-hosp-data.csv"
  )
)
forecast_dates_inter = seq(
  from = as.Date("2024-05-15"), 
  to = as.Date("2024-07-31"), 
  by = "7 days"
)
subset_hosp_df = county_hosp_df %>%
  filter(
    date %in% forecast_dates_inter
  ) %>%
  mutate(
    actual_hosp = hospitalized_covid_patients
  ) %>%
  select(
    date, actual_hosp, county
  )


## Ours
forecast_dates_inter = seq(
  from = as.Date("2024-05-15"), 
  to = as.Date("2024-07-31"), 
  by = "7 days"
)
prepper = \(forecast_obj, county, model){
  forecast_dates_inter = seq(
    from = as.Date("2024-05-15"), 
    to = as.Date("2024-07-31"), 
    by = "7 days"
  )
  forecast_obj %>%
    pivot_longer(
      cols = -forecast_dates
    ) %>%
    group_by(forecast_dates, name) %>%
    mutate(
      pp_samples = value %>%
        str_remove_all("Any\\[|\\]") %>%
        str_split(",", simplify = FALSE) %>%
        map(as.numeric),
      forecast_horizon = str_remove_all(name, "forecast+"),
      forecast_horizon = as.numeric(forecast_horizon),
      forecast_date_w_horizon = forecast_dates + forecast_horizon
    )%>%
    unnest(pp_samples) %>%
    ungroup() %>%
    filter(
      forecast_date_w_horizon %in% forecast_dates_inter,
      forecast_horizon != 21
    ) %>%
    group_by(forecast_horizon, forecast_date_w_horizon) %>%
    mutate(
      draw = row_number()
    ) %>%
    ungroup() %>%
    select(-forecast_dates, -name, -value) %>%
    mutate(
      county = county,
      model = model
    ) %>%
    group_by(
      forecast_horizon, forecast_date_w_horizon, county, model
    ) 
}
our_forecast_obj = rbind(
  prepper(
    read_csv(
      here(
        "results/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
        "orange",
        "hosp-ww",
        "forecast-object",
        "forecast-obj.csv"
      )
    ), 
    "Orange", 
    "EIHR-h-ww"
  ),
  prepper(
    read_csv(
      here(
        "results/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
        "orange",
        "hosp-only",
        "forecast-object",
        "forecast-obj.csv"
      )
    ), 
    "Orange", 
    "EIHR-h"
  ),
  prepper(
    read_csv(
      here(
        "results/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
        "san-diego",
        "hosp-ww",
        "forecast-object",
        "forecast-obj.csv"
      )
    ), 
    "San Diego", 
    "EIHR-h-ww"
  ),
  prepper(
    read_csv(
      here(
        "results/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
        "san-diego",
        "hosp-only",
        "forecast-object",
        "forecast-obj.csv"
      )
    ), 
    "San Diego", 
    "EIHR-h"
  ),
  prepper(
    read_csv(
      here(
        "results/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
        "san-francisco",
        "hosp-ww",
        "forecast-object",
        "forecast-obj.csv"
      )
    ), 
    "San Francisco", 
    "EIHR-h-ww"
  ),
  prepper(
    read_csv(
      here(
        "results/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
        "san-francisco",
        "hosp-only",
        "forecast-object",
        "forecast-obj.csv"
      )
    ), 
    "San Francisco", 
    "EIHR-h"
  )
)
quantile_levels = c(0.025,0.10,0.25,0.5,0.75,0.90,0.975)
prepped_ours = our_forecast_obj %>%
  group_by(forecast_horizon,
           forecast_date_w_horizon,
           county,
           model) %>%
  reframe(
    quantile_level = quantile_levels,
    forecast = quantile(
      pp_samples,
      probs = quantile_levels,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  select(
    forecast_date = forecast_date_w_horizon,
    forecast, quantile_level, model, forecast_horizon, county
  )%>%
  filter(
    forecast_horizon %in% c(7, 14)
  )

## CalCAT
calcat_forecast_obj = read_csv(
  here(
    "results/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/forecasts.csv"
  )
) %>%
  filter(
    forecast_horizon %in% c(7, 14),
    date %in% forecast_dates_inter
  ) %>%
  pivot_longer(
    cols = starts_with("lower_") | starts_with("upper_") | starts_with("median"),
    names_to = "quantile_name",
    values_to = "predicted"
  ) %>%
  mutate(
    quantile_level = case_when(
      quantile_name == "lower_95th" ~ 0.025,
      quantile_name == "lower_80th" ~ 0.10,
      quantile_name == "lower_50th" ~ 0.25,
      quantile_name == "median"     ~ 0.5,
      quantile_name == "upper_50th" ~ 0.75,
      quantile_name == "upper_80th" ~ 0.90,
      quantile_name == "upper_95th" ~ 0.975,
      TRUE ~ NA_real_
    )
  ) %>%
  select(
    forecast_date = date, forecast = predicted, quantile_level, model, forecast_horizon, county
  )

## ARIMAX
arimax_fc_obj = read_csv(
  here(
    "results/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/arimax-fc.csv"
  )
) %>%
  select(-training_forecast_date) %>%
  filter(
    forecast_horizon %in% c(7, 14),
    forecast_date %in% forecast_dates_inter
  )

## Combining
forecast_obj = rbind(
  prepped_ours,
  calcat_forecast_obj,
  arimax_fc_obj
) %>%
  mutate(
    model = case_when(
      model == "log-scale-ARIMAX-21-and-14-day-lag" ~ "log-scale-ARIMAX-3-and-2-week-lag",
      model == "nat-scale-ARIMAX-21-and-14-day-lag" ~ "nat-scale-ARIMAX-3-and-2-week-lag",
      model == "log-scale-ARIMAX-14-day-lag" ~ "log-scale-ARIMAX-2-week-lag",
      model == "nat-scale-ARIMAX-14-day-lag" ~ "nat-scale-ARIMAX-2-week-lag",
      model == "log-scale-ARIMAX-21-day-lag" ~ "log-scale-ARIMAX-3-week-lag",
      model == "nat-scale-ARIMAX-21-day-lag" ~ "nat-scale-ARIMAX-3-week-lag",
      .default = model
    )
  ) %>%
  mutate(
    quantile_level = round(quantile_level, 6)
  )
forecast_obj %>%
  distinct(model, quantile_level) %>%
  count(model, name = "n_quantiles") %>%
  arrange(n_quantiles)
forecast_obj %>%
  count(forecast_date, county, forecast_horizon, model, quantile_level, name = "n") %>%
  filter(n > 1) %>%
  arrange(desc(n))
forecast_obj_common = forecast_obj
forecast_obj_common %>%
  mutate(forecast_date = as.Date(forecast_date)) %>%
  group_by(model) %>%
  summarise(
    n_total_dates = n_distinct(forecast_date),
    n_matching_dates = n_distinct(forecast_date[forecast_date %in% forecast_dates_inter]),
    .groups = "drop"
  ) %>%
  mutate(
    match_rate = round(n_matching_dates / n_total_dates, 3)
  ) %>%
  arrange(desc(n_matching_dates))
# target_q = arimax_fc_obj %>%
#   distinct(quantile_level) %>%
#   pull(quantile_level)
# target_q2 = setdiff(target_q, c(0.25, 0.75))
# forecast_obj_common = forecast_obj %>%
#   filter(quantile_level %in% target_q2)
# forecast_obj_common %>%
#   distinct(model, quantile_level) %>%
#   count(model, name = "n_quantiles") %>%
#   arrange(n_quantiles)
# forecast_obj_common %>%
#   count(forecast_date, county, forecast_horizon, model, quantile_level, name = "n") %>%
#   filter(n > 1) %>%
#   arrange(desc(n))


## Creating Ensembles
#hosp_only_models = c("log-scale-ARIMA", "log-scale-Holt", "log-scale-rw")
#hosp_ww_models = c("log-scale-ARIMAX-3-week-lag")
hosp_only_models = c("ARIMA", "Holt", "rw")
hosp_ww_models = c("ARIMAX-3-week-lag")
make_ensemble = \(data, model_subset, ensemble_name) {
  data %>%
    group_by(forecast_date, county, forecast_horizon, quantile_level) %>%
    summarise(
      forecast = mean(forecast, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(model = ensemble_name)
}
baseline = forecast_obj_common %>%
  filter(
    str_detect(model, paste(hosp_only_models, collapse = "|")),
    !str_detect(model, hosp_ww_models)
  )
arimax_ens = make_ensemble(
  data = forecast_obj_common %>%
    filter(
      str_detect(model, paste(hosp_ww_models, collapse = "|"))
    ),
  model_subset = unique(forecast_obj_common %>%
    filter(
      str_detect(model, paste(hosp_ww_models, collapse = "|"))
    )),
  ensemble_name = "ens-ARIMAX-only"
)
arimax_w_baseline = rbind(
  baseline,
  arimax_ens
)
eihr_h_ww_w_baseline = forecast_obj_common %>%
  filter(
    str_detect(model, paste(c(hosp_only_models, "EIHR-h-ww"), collapse = "|")),
    !str_detect(model, hosp_ww_models)
  )
all = forecast_obj_common %>%
  filter(
    str_detect(model, paste(c(hosp_only_models, "EIHR-h-ww"), collapse = "|"))
  )
ens_baseline = make_ensemble(
  data = baseline,
  model_subset = unique(baseline),
  ensemble_name = "ens-baseline"
)
ens_arimax_w_baseline = make_ensemble(
  data = arimax_w_baseline,
  model_subset = unique(arimax_w_baseline),
  ensemble_name = "ens-ARIMAX-w-baseline"
)
ens_eihr_h_ww_w_baseline = make_ensemble(
  data = eihr_h_ww_w_baseline,
  model_subset = unique(eihr_h_ww_w_baseline),
  ensemble_name = "ens-EIHR-h-ww-w-baseline"
)
ens_all = make_ensemble(
  data = all,
  model_subset = unique(all),
  ensemble_name = "ens-all"
)

ensemble_obj = bind_rows(
  ens_baseline,
  ens_arimax_w_baseline,
  ens_eihr_h_ww_w_baseline,
  ens_all
)
forecast_obj_w_ensembles = bind_rows(
  forecast_obj_common,
  ensemble_obj
)
forecast_obj_w_ensembles %>%
  distinct(model) %>%
  arrange(model)
forecast_obj_w_ensembles %>%
  count(forecast_date, county, forecast_horizon, model, quantile_level, name = "n") %>%
  filter(n > 1) %>%
  arrange(desc(n))

## writing
write_csv(
  forecast_obj_w_ensembles,
  here(
    "results/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
    "final-forecast-obj.csv"
  )
)
