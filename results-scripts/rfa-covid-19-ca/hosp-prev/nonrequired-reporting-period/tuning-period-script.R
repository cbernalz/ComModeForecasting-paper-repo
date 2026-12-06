library(tidyverse)
library(here)
library(patchwork)
library(brms)
library(formattable)
library(bayesplot)

## Data loading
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
subset_county_hosp_df = county_hosp_df %>%
  filter(
    period == "Tuning"
  )
subset_county_ww_df = county_ww_df %>%
  filter(
    period == "Tuning"
  )
prepped_county_hosp_df = data_frame(
  hosp = subset_county_hosp_df$hospitalized_covid_patients,
  obstimes_hosp = subset_county_hosp_df$obstimes_hosp,
  county = subset_county_hosp_df$county
)
prepped_county_ww_df = data_frame(
  ww = subset_county_ww_df$log_conc,
  obstimes_ww = subset_county_ww_df$obstimes_ww,
  county = subset_county_ww_df$county
)


prepped_county_hosp_df = prepped_county_hosp_df %>%
  mutate(
    hosp = case_when(
      (obstimes_hosp %in% c(69,70) & county == "Orange") ~ median(c(81,189)),
      (obstimes_hosp == 87 & county == "Orange") ~ 120,
      .default = hosp
    )
  )

## Spline funcs
run_nb_spline <- function(data, 
                          seed = 2025,
                          iter = 2000,
                          warmup = 1000,
                          thin = 10, 
                          refresh = 0,
                          adapt_delta = 0.99) {
  spline_model <- brm(bf(hosp ~ s(obstimes_hosp)),
                      data = data, family = negbinomial(),
                      prior = prior(gamma(1, 0.001), class = "shape") ,
                      cores = 4, seed = seed,
                      iter = iter, warmup = warmup, thin = thin, refresh = refresh,
                      control = list(adapt_delta = adapt_delta))
  
  return(spline_model)
}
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
  temp_hosp_df = prepped_county_hosp_df %>%
    filter(
      county == curr_county
    )
  temp_ww_df = prepped_county_ww_df %>%
    filter(
      county == curr_county
    )
  
  hosp_spline = run_nb_spline(temp_hosp_df)
  hosp_posterior_samples = as_draws_array(hosp_spline, variable = "shape")
  hosp_posterior_df = data_frame(shape = hosp_posterior_samples)
  
  ww_spline = run_normal_model(temp_ww_df)
  ww_posterior_samples = as_draws_array(ww_spline, variable = "sigma")
  ww_posterior_df = data_frame(sigma = ww_posterior_samples)
  
  curr_raw_spline_list = list(
    hosp_spline = hosp_spline,
    ww_spline = ww_spline
  )
  raw_county_spline_list[[curr_county]] = curr_raw_spline_list
  
  
  curr_county_list = list(
    hosp_posterior_df = hosp_posterior_df,
    ww_posterior_df = ww_posterior_df
  )
  county_spline_mean_sd_df = rbind(
    county_spline_mean_sd_df,
    data_frame(
      county = curr_county,
      ww_mean = mean(ww_posterior_df$sigma),
      ww_sd = sd(ww_posterior_df$sigma),
      hosp_mean = mean(hosp_posterior_df$shape),
      hosp_sd = sd(hosp_posterior_df$shape)
    )
  )
  
  county_spline_list[[curr_county]] = curr_county_list
}


orange_hosp_spline = raw_county_spline_list$Orange$hosp_spline
san_diego_hosp_spline = raw_county_spline_list$`San Diego`$hosp_spline
san_fran_hosp_spline = raw_county_spline_list$`San Francisco`$hosp_spline



model = raw_county_spline_list$Orange$ww_spline

observed_y = model$data$ww 
time = model$data$time     

yrep = posterior_predict(model)



ppc_ribbon(y = observed_y, yrep = yrep, x = time)



plot(orange_hosp_spline)
plot(san_diego_hosp_spline)
plot(san_fran_hosp_spline)


orange_smoother = conditional_smooths(orange_hosp_spline)
plot(orange_smoother)
pp_check(san_diego_hosp_spline)



# Extract smooth term (spline shape) from the brms model
smooths = conditional_smooths(san_diego_hosp_spline)
plot(smooths)


## Orange
orange_preds = fitted(
  orange_hosp_spline,
  newdata = prepped_county_hosp_df %>% filter(county == "Orange"),
  probs = c(0.025, 0.975)
)
orange_pred_df = data_frame(
  obstimes_hosp = (prepped_county_hosp_df %>% filter(county == "Orange"))$obstimes_hosp,
  estimate = orange_preds[, "Estimate"],
  lower = orange_preds[, "Q2.5"],
  upper = orange_preds[, "Q97.5"],
  county = "Orange"
)
## San Diego
san_diego_preds = fitted(
  san_diego_hosp_spline,
  newdata = prepped_county_hosp_df %>% filter(county == "San Diego"),
  probs = c(0.025, 0.975)
)
san_diego_pred_df = data_frame(
  obstimes_hosp = (prepped_county_hosp_df %>% filter(county == "San Diego"))$obstimes_hosp,
  estimate = san_diego_preds[, "Estimate"],
  lower = san_diego_preds[, "Q2.5"],
  upper = san_diego_preds[, "Q97.5"],
  county = "San Diego"
)
## San Francisco
san_fran_preds = fitted(
  san_fran_hosp_spline,
  newdata = prepped_county_hosp_df %>% filter(county == "San Francisco"),
  probs = c(0.025, 0.975)
)
san_fran_pred_df = data_frame(
  obstimes_hosp = (prepped_county_hosp_df %>% filter(county == "San Francisco"))$obstimes_hosp,
  estimate = san_fran_preds[, "Estimate"],
  lower = san_fran_preds[, "Q2.5"],
  upper = san_fran_preds[, "Q97.5"],
  county = "San Francisco"
)
pred_df = rbind(
  orange_pred_df,
  san_diego_pred_df,
  san_fran_pred_df
)
spline_plot = ggplot() +
  geom_point(
    data = prepped_county_hosp_df,
    aes(
      x = obstimes_hosp,
      y = hosp
    )
  ) +
  #geom_ribbon(
  #  data = pred_df,
  #  aes(
  #    x = obstimes_hosp,
  #    ymin = lower,
  #    ymax = upper
  #  ),
  #  fill = "dodgerblue",
  #  alpha = 0.2
  #) +
  geom_line(
    data = pred_df,
    aes(
      x = obstimes_hosp,
      y = estimate
    ),
    color = "dodgerblue",
    size = 1
  ) +
  labs(
    title = "Bayesian B-Spline Fit to Tuning Period Data",
    x = "Time",
    y = "Hosp"
  ) +
  theme_bw() +
  facet_grid(county~., 
             #scales = "free"
  ) + 
  theme(
    plot.background = element_rect(fill = "whitesmoke"),
    strip.background = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA),
    plot.title = element_text(face = "bold", size = 18),
    plot.subtitle = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.text = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    text = element_text(size = 18)
  )
spline_plot


orange_samples_df = data_frame(
  as.data.frame(
    county_spline_list$Orange$hosp_posterior_df$shape
  ),
  county = "Orange"
)
san_diego_samples_df = data_frame(
  as.data.frame(
    county_spline_list$`San Diego`$hosp_posterior_df$shape
  ),
  county = "San Diego"
)
san_fran_samples_df = data_frame(
  as.data.frame(
    county_spline_list$`San Francisco`$hosp_posterior_df$shape
  ),
  county = "San Francisco"
)
samples_df = rbind(
  orange_samples_df,
  san_diego_samples_df,
  san_fran_samples_df
) %>%
  `colnames<-`(c("1", "2", "3", "4",  "county")) %>%
  group_by(county) %>%
  mutate(
    draw = 1:n()
  ) %>%
  pivot_longer(
    cols = -c(county, draw),
    names_to = "chain"
  )
comb_samples_df = samples_df %>%
  mutate(param = "sigma_hosp")
samples_post = ggplot(samples_df) +
  geom_density(
    aes(
      x = value
    ),
    fill = "dodgerblue",
    color = "dodgerblue",
    alpha = 0.2
  ) +
  labs(
    title = "Posterior Distribution",
    x = "Overdispersion",
    y = "Denisty"
  ) +
  facet_wrap(county~., scales = "free") +
  theme_bw() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    plot.background = element_rect(fill = "whitesmoke"),
    strip.background = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA),
    plot.title = element_text(face = "bold", size = 18),
    plot.subtitle = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.text = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    text = element_text(size = 18)
  )
samples_post
samples_trace = ggplot(samples_df) +
  geom_line(
    aes(
      x = draw,
      y = value,
      color = chain
    )
  ) +
  labs(
    title = "Trace Plot",
    x = "Draw",
    y = "Sampled Value"
  ) +
  facet_wrap(county~., scales = "free") +
  theme_bw() + 
  theme(
    plot.background = element_rect(fill = "whitesmoke"),
    strip.background = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA),
    plot.title = element_text(face = "bold", size = 18),
    plot.subtitle = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.text = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    text = element_text(size = 18)
  )
samples_trace

rbind(
  orange_samples_df,
  san_diego_samples_df,
  san_fran_samples_df
) %>%
  group_by(county) %>%
  summarise(
    chain_1_median = round(median(`1.shape`)),
    chain_1_sd = round(sd(`1.shape`)),
    chain_2_median = round(median(`2.shape`)),
    chain_2_sd = round(sd(`2.shape`)),
    chain_3_median = round(median(`3.shape`)),
    chain_3_sd = round(sd(`3.shape`)),
    chain_4_median = round(median(`4.shape`)),
    chain_4_sd = round(sd(`4.shape`),2)
  ) %>%
  formattable()


spline_plot + (samples_post / samples_trace)





extract_plot_data = function(model, county_name) {
  df = model$data
  df$time = df$obstimes_hosp
  df$y = df$hosp
  
  preds = posterior_predict(model)
  
  pred_summary = as.data.frame(
    t(
      apply(
        preds, 
        2, 
        function(x) {
          c(median = median(x), lower = quantile(x, 0.025), upper = quantile(x, 0.975))
        }
      )
    )
  )
  
  plot_df = df %>%
    mutate(pred_median = pred_summary$median,
           pred_lower = pred_summary$lower,
           pred_upper = pred_summary$upper,
           county = county_name)
  
  return(plot_df)
}

county_list = list(
  Orange = raw_county_spline_list$Orange$hosp_spline,
  `San Diego` = raw_county_spline_list$`San Diego`$hosp_spline,
  `San Francisco` = raw_county_spline_list$`San Francisco`$hosp_spline
)
plot_data = bind_rows(
  lapply(
    names(county_list), 
    function(name) {
      extract_plot_data(county_list[[name]], county_name = name)
    }
  )
)
pp_plot = ggplot(
  plot_data, 
  aes(
    x = obstimes_hosp, 
    y = y
  )
) +
  geom_line(
    size = 0.8, 
    alpha = 0.6
  ) +
  geom_ribbon(
    aes(
      ymin = pred_lower, 
      ymax = pred_upper
    ), 
    fill = "dodgerblue", 
    alpha = 0.3
  ) +
  geom_line(
    aes(
      y = pred_median
    ), 
    color = "blue"
  ) +
  facet_wrap(
    county~., 
    scales = "free_y",
    ncol = 1
  ) +
  labs(
    title = "Posterior Predictive - 95th",
    x = "Time",
    y = "Observed and Predicted WW"
  ) +
  theme_bw()



pp_plot + spline_plot + (samples_post / samples_trace)  +
  plot_annotation(
    title = "Nonrequired Reporting Period"
  ) &
  theme_bw()

nonreq_pp_plot = pp_plot +
  coord_cartesian(ylim = c(0,400))
nonreq_pp_plot = nonreq_pp_plot  + 
  labs(
    y = "Hospitalizations",
    title = "Nonrequired Reporting Period Posterior Predictive"
  )

# normpp_draws <- add_linpred_draws(prepped_county_hosp_df %>% filter(county == "San Diego"), san_diego_hosp_spline, cores = 4) %>%
#   ungroup() %>%
#   dplyr::select(obstimes_hosp, .linpred) %>%
#   group_by(obstimes_hosp) %>%
#   median_qi(.width = c(0.5, 0.8, 0.95))
# 
# normpp_graph_data <- prepped_county_hosp_df %>% filter(county == "San Diego") %>%
#   left_join(normpp_draws, by = "obstimes_hosp")
# 
# normspline_case_plot <- normpp_graph_data %>%
#   ggplot(aes(x = obstimes_hosp, y = .linpred, ymin = .lower, ymax = .upper)) +
#   geom_lineribbon(aes(x = obstimes_hosp,fill = fct_rev(ordered(.width)))) +
#   theme_bw() +
#   ylab("Log Concentration") +
#   xlab("Date") +
#   #geom_point(aes(x = obstimes_hosp, y = hosp),  col = "#F8766D") +
#   #geom_line(aes(x = obstimes_hosp, y = hosp, col = "#F8766D")) +
#   ggtitle("N1 Norm Spline PP") +
#   theme(text = element_text(size = 14),
#         panel.grid.major.x = element_blank(),
#         panel.grid.minor.x = element_blank()) +
#   xlab("") +
#   scale_fill_brewer(name = "Credible Interval Width") +
#   scale_linetype(name = NULL) +
#   theme(legend.background = element_rect(fill="transparent")) +
#   xlab("Date")
# normspline_case_plot





results = map_dfr(names(county_spline_list), function(county) {
  map_dfr(names(county_spline_list[[county]]), function(df_name) {
    df = county_spline_list[[county]][[df_name]]
    
    # Choose the correct column depending on the df_name
    column_name = if (df_name == "ww_posterior_df") "sigma" else "shape"
    
    values = log(df[[column_name]])
    
    
    tibble(
      county = county,
      posterior_df = paste("log", df_name, sep = "_"),
      mean = mean(values),
      sd = sd(values),
      variance = var(values)
    )
  })
})
print(results)




orange_samples_df = data_frame(
  as.data.frame(
    county_spline_list$Orange$ww_posterior_df$sigma
  ),
  county = "Orange"
)
san_diego_samples_df = data_frame(
  as.data.frame(
    county_spline_list$`San Diego`$ww_posterior_df$sigma
  ),
  county = "San Diego"
)
san_fran_samples_df = data_frame(
  as.data.frame(
    county_spline_list$`San Francisco`$ww_posterior_df$sigma
  ),
  county = "San Francisco"
)
samples_df = rbind(
  orange_samples_df,
  san_diego_samples_df,
  san_fran_samples_df
) %>%
  `colnames<-`(c("1", "2", "3", "4",  "county")) %>%
  group_by(county) %>%
  mutate(
    draw = 1:n()
  ) %>%
  pivot_longer(
    cols = -c(county, draw),
    names_to = "chain"
  )
comb_samples_df = rbind(
  comb_samples_df,
  samples_df %>%
    mutate(param = "sigma_ww")
)
  


 write_csv(
   comb_samples_df,
   here(
     "results/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
     "tuning-spline-results-post-samples.csv"
   )
)
#  write_csv(
#    results,
#    here(
#      "data/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
#      "tuning-spline-results.csv"
#    )
# )

