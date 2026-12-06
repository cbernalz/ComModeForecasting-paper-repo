library(tidyverse)
library(here)
library(patchwork)
library(brms)
library(formattable)
library(bayesplot)


## Data
county_hosp_df = read_csv(
  here(
    "data/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
    "prepped-hosp-data.csv"
  )
)
county_ww_df = read_csv(
  here(
    "data/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
    "prepped-ww-data.csv"
  )
)
# subset_county_hosp_df = county_hosp_df %>%
#   filter(
#     period != "Tuning"
#   )
# subset_county_ww_df = county_ww_df %>%
#   filter(
#     period != "Tuning"
#   )
prepped_county_hosp_df = data_frame(
  hosp = county_hosp_df$hospitalized_covid_patients,
  obstimes_hosp = county_hosp_df$obstimes_hosp,
  county = county_hosp_df$county
)
prepped_county_ww_df = data_frame(
  ww = county_ww_df$log_conc,
  obstimes_ww = county_ww_df$obstimes_ww,
  county = county_ww_df$county
)


## Spline Model
run_normal_model <- function(data,
                             seed = 2025,
                             iter = 5000,
                             warmup = 2000,
                             thin = 10,
                             refresh = 0,
                             adapt_delta = 0.99) {
  normal_model <- brm(bf(ww ~ s(obstimes_ww)), 
                      data = data, family = gaussian(),
                      cores = 4, seed = seed, 
                      iter = iter, warmup = warmup, 
                      thin = thin, refresh = refresh, 
                      control = list(adapt_delta = adapt_delta))
  return(normal_model)
}



## Run Splines
# Counties
counties = levels(factor(prepped_county_hosp_df$county))
county_spline_list = list()
county_spline_mean_sd_df = data_frame(
  county = NULL,
  ww_mean = NULL,
  ww_sd = NULL,
  hosp_mean = NULL,
  hosp_sd = NULL
)
raw_county_spline_list = list()
for (curr_county in counties) {
  temp_ww_df = prepped_county_ww_df %>%
    filter(
      county == curr_county
    )
  
  ww_spline = run_normal_model(temp_ww_df)
  ww_posterior_samples = as_draws_array(ww_spline, variable = "sigma")
  ww_posterior_df = data_frame(sigma = ww_posterior_samples)
  
  curr_raw_spline_list = list(
    ww_spline = ww_spline
  )
  raw_county_spline_list[[curr_county]] = curr_raw_spline_list
}


## Predicting missing using spline
ww_full = county_ww_df %>%
  mutate(date = as.Date(date)) %>%
  group_by(county) %>%
  complete(date = seq(min(date, na.rm = TRUE), max(county_hosp_df$date, na.rm = TRUE), by = "day")) %>%
  arrange(date, .by_group = TRUE) %>%
  mutate(
    obstimes_ww = as.integer(date - min(date, na.rm = TRUE)) + 1
  ) %>%
  ungroup()

predict_one_county = function(county_name, ww_full_df, raw_spline_list) {
  fit = raw_spline_list[[county_name]]$ww_spline
  
  newdata = ww_full_df %>%
    filter(county == county_name) %>%
    select(obstimes_ww)
  
  epred = posterior_epred(fit, newdata = newdata)
  
  pred_df = ww_full_df %>%
    filter(county == county_name) %>%
    mutate(
      ww_spline_mean = colMeans(epred),
      ww_spline_sd   = apply(epred, 2, sd),
      ww_spline_q05  = apply(epred, 2, quantile, probs = 0.05),
      ww_spline_q95  = apply(epred, 2, quantile, probs = 0.95)
    )
  
  pred_df
}

ww_filled = map_dfr(
  unique(ww_full$county),
  ~ predict_one_county(.x, ww_full, raw_county_spline_list)
) %>%
  mutate(
    ww_filled = if_else(is.na(log_conc), ww_spline_mean, log_conc),
    ww_was_imputed = is.na(log_conc)
  )

 write_csv(
   ww_filled,
   here(
     "data/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
     "interp-prepped-ww-data.csv"
   )
)
 