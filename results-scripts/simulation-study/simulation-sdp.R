library(tidyverse)
library(here)
library(patchwork)
library(formattable)
library(paletteer)
library(sns) 
library(scoringutils)
# Custom theme
custom_theme = theme_bw() + 
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    plot.background = element_rect(fill = "whitesmoke"),
    strip.background = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA),
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.text = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    legend.position = "bottom"
  )
curve = "curve-3"         ## Make sure Curve has results in folder
seed = "simulation-seed-1"## Make sure seed of curve has results in folder

result_path = here("results/simulation-study")
data_path = here(
  "data/simulation-study/",
  curve,
  paste(seed, ".csv", sep="")
)

prior_path = here("results/simulation-study/")

eihr_h_ww_raw_pp = read_csv(
  here(
    result_path, 
    "eihr-h-ww",
    curve,
    "raw",
    seed,
    "pp.csv"
  )
)
eihr_h_ww_raw_gq =  read_csv(
  here(
    result_path, 
    "eihr-h-ww",
    curve,
    "raw",
    seed,
    "gq.csv"
  )
)
eihr_h_ww_raw_samples =  read_csv(
  here(
    result_path, 
    "eihr-h-ww",
    curve,
    "raw",
    seed,
    "samples.csv"
  )
)
# ## Priors
eihr_h_ww_prior_pp = read_csv(
  here(
    result_path,
    "eihr-h-ww",
    curve,
    "priors",
    seed,
    "pp.csv"
  )
)
eihr_h_ww_prior_gq =  read_csv(
  here(
    result_path,
    "eihr-h-ww",
    curve,
    "priors",
    seed,
    "gq.csv"
  )
)
eihr_h_ww_prior_samples =  read_csv(
  here(
    result_path,
    "eihr-h-ww",
    curve,
    "priors",
    seed,
    "samples.csv"
  )
)

## Reading in data from path in preliminaries, ww is assumed to be included.
df = read_csv(data_path)


hosp_data_plot = ggplot(df) +
  geom_line(
    aes(
      x = time,
      y = obs_hosp_count
    ),
    linetype = "dashed"
  ) +
  geom_point(
    aes(
      x = time,
      y = obs_hosp_count
    ),
    size = 2.5
  ) +
  expand_limits(
    y = 0
  ) +
  labs(
    y = "Hospitalizations",
    x = "Time"
  ) +
  custom_theme +
  theme(axis.text.y = element_text())
ww_data_plot = ggplot(df) +
  geom_line(
    data = df,
    aes(
      x = time,
      y = obs_log_mean_copiesten
    ),
    linetype = "dashed"
  ) +
  geom_point(
    data = df,
    aes(
      x = time,
      y = obs_log_mean_copiesten
    ),
    size = 2.5
  ) +
  #expand_limits(
  #  y = 0
  #) +
  labs(
    y = "Log Conc",
    x = "Time",
  ) +
  custom_theme +
  theme(axis.text.y = element_text())
rt_plot = ggplot(df) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed",
    color = "red"
  ) +
  geom_point(
    aes(
      x = time,
      y = rt,
    )
  ) +
  labs(
    y = "Rt",
    x = "Time",
    color = "Period"
  ) +
  scale_y_log10() +
  custom_theme +
  theme(axis.text.y = element_text())

ww_data_plot / hosp_data_plot / rt_plot + 
  plot_layout(
    guides = "collect",
    axes = "collect"
  )


prepped_pp = eihr_h_ww_raw_pp %>%
  select(-iteration, -chain) %>%
  pivot_longer(
    everything()
  ) %>%
  filter(
    str_detect(name, "data_wastewater") | str_detect(name, "data_hosp")
  ) %>%
  mutate(
    obstime = str_extract(
      name, 
      "(?<=\\[)\\d+(?=\\])"
    ),
    obstime = as.numeric(obstime),
    param = str_extract(name, "^[^\\[]+")
  ) %>%
  select(-name) %>%
  group_by(obstime, param) %>%
  summarize(
    lower_50th = quantile(value, 0.25),
    lower_80th = quantile(value, 0.1),
    lower_95th = quantile(value, 0.025),
    upper_50th = quantile(value, 0.75),
    upper_80th = quantile(value, 0.9),
    upper_95th = quantile(value, 0.975),
    median = median(value)
  ) %>%
  arrange(
    as.numeric(obstime)
  )

# hosp plot
hosp_pp_plot = ggplot() +
  geom_ribbon(
    data = prepped_pp %>% filter(param == "data_hosp"),
    aes(
      x = obstime,
      ymin = lower_50th,
      ymax = upper_50th
    ),
    fill = "dodgerblue",
    alpha = 0.35
  ) +
  geom_ribbon(
    data = prepped_pp %>% filter(param == "data_hosp"),
    aes(
      x = obstime,
      ymin = lower_80th,
      ymax = upper_80th
    ),
    fill = "dodgerblue",
    alpha = 0.25,
  ) +
  geom_ribbon(
    data = prepped_pp %>% filter(param == "data_hosp"),
    aes(
      x = obstime,
      ymin = lower_95th,
      ymax = upper_95th
    ),
    fill = "dodgerblue",
    alpha = 0.1
  ) +
  geom_line(
    data = prepped_pp %>% filter(param == "data_hosp"),
    aes(
      x = obstime,
      y = median,
    ),
    color = "dodgerblue"
  ) +
  geom_line(
    data = df,
    aes(
      x = time,
      y = obs_hosp_count,
    ),
    linetype = "dashed"
  ) +
  geom_point(
    data = df,
    aes(
      x = time,
      y = obs_hosp_count
    ),
    size = 2.5
  ) +
  expand_limits(
    y = 0
  ) +
  labs(
    title = "Posterior Predictive - Hospitalizations",
    y = "Hospitalizations",
    x = "Time",
  ) +
  custom_theme +
  theme(axis.text.y = element_text())
# ww plot
ww_pp_plot = ggplot() +
  geom_ribbon(
    data = prepped_pp %>% filter(param == "data_wastewater"),
    aes(
      x = obstime,
      ymin = lower_50th,
      ymax = upper_50th
    ),
    fill = "dodgerblue",
    alpha = 0.35
  ) +
  geom_ribbon(
    data = prepped_pp %>% filter(param == "data_wastewater"),
    aes(
      x = obstime,
      ymin = lower_80th,
      ymax = upper_80th
    ),
    fill = "dodgerblue",
    alpha = 0.25,
  ) +
  geom_ribbon(
    data = prepped_pp %>% filter(param == "data_wastewater"),
    aes(
      x = obstime,
      ymin = lower_95th,
      ymax = upper_95th
    ),
    fill = "dodgerblue",
    alpha = 0.1
  ) +
  geom_line(
    data = prepped_pp %>% filter(param == "data_wastewater"),
    aes(
      x = obstime,
      y = median,
    ),
    color = "dodgerblue"
  ) +
  geom_line(
    data = df,
    aes(
      x = time,
      y = obs_log_mean_copiesten,
    ),
    linetype = "dashed"
  ) +
  geom_point(
    data = df,
    aes(
      x = time,
      y = obs_log_mean_copiesten,
    ),
    size = 2.5
  ) +
  #expand_limits(
  #  y = 0
  #) +
  labs(
    title = "Posterior Predictive - Wastewater Concentrations",
    y = "Log Conc",
    x = "Time",
  ) +
  theme_bw() +
  theme(axis.text.y = element_text())

pp_plots = ww_pp_plot / hosp_pp_plot + 
  plot_layout(
    guides = "collect",
    axes = "collect"
  ) &
  theme(
    legend.position = "bottom"
  )


params_of_inter = c("E_init", "I_init", "H_init", 
                    "gamma", "nu", "epsilon", 
                    "rho_gene", "sigma_ww", "sigma_hosp",
                    "sigma_Rt", "sigma_w", "rt_init", "w_init")
param_trace_plot = eihr_h_ww_raw_gq %>%
  pivot_longer(
    cols = -c(chain, iteration)
  ) %>%
  filter(
    name %in% params_of_inter
  ) %>%
  mutate(
    name = factor(
      name,
      levels = params_of_inter
    ),
    chain = factor(chain)
  ) %>%
  ggplot(
    aes(
      x = iteration,
      y = value,
      color = chain
    )
  ) +
  geom_line() +
  scale_color_paletteer_d("fishualize::Acanthurus_coeruleus") +
  facet_wrap(
    .~name,
    scales = "free"
  ) +
  labs(
    y = "Sample",
    x = "Iteration",
    color = "Chain"
  ) +
  custom_theme +
  theme(
    axis.text.y = element_text()
  )
lp_trace_plot = eihr_h_ww_raw_samples %>%
  select(iteration, chain, log_density) %>%
  mutate(chain = factor(chain)) %>%
  ggplot(
    aes(
      x = iteration,
      y = log_density,
      color = chain
    )
  ) +
  geom_line() +
  scale_color_paletteer_d("fishualize::Acanthurus_coeruleus") +
  labs(
    y = "Log-like",
    x = "Iteration",
    color = "Chain"
  ) +
  custom_theme +
  theme(
    axis.text.y = element_text(),
    axis.title.x = element_blank()
  )

trace_plot = (lp_trace_plot) / param_trace_plot +
  plot_layout(
    guides = "collect",
    heights = c(1,3)
  ) &
  theme(
    legend.position = "bottom"
  ) &
  guides(
    color = "none"
  )


params_of_inter = c("E_init", "I_init", "H_init", 
                    "gamma", "nu", "epsilon", 
                    "rho_gene", "sigma_ww", "sigma_hosp",
                    "sigma_Rt", "sigma_w", "rt_init", "w_init")
eihr_h_ww_raw_gq %>%
  pivot_longer(
    cols = -c(chain, iteration)
  ) %>%
  filter(
    name %in% params_of_inter
  ) %>%
  mutate(
    Parameter = factor(
      name,
      levels = params_of_inter
    ),
    Chain = factor(chain)
  ) %>%
  select(-chain, -name) %>%
  group_by(Chain, Parameter) %>%
  summarise(
    `Effective Sample Size` = ess(value)
  ) %>%
  formattable(
    list(
      `Effective Sample Size` = formatter(
        "span", 
        style = x ~ ifelse(
          x > 1000, 
          "color: green;", 
          "color: red;"
        )
      )
    )
  )



params_of_inter = c("E_init", "I_init", "H_init",
                    "gamma", "nu", "epsilon",
                    "rho_gene", "sigma_ww", "sigma_hosp",
                    "sigma_Rt", "sigma_w", "rt_init", "w_init")
acf_plot = eihr_h_ww_raw_gq %>%
  pivot_longer(
    cols = -c(chain, iteration)
  ) %>%
  filter(
    name %in% params_of_inter
  ) %>%
  mutate(
    name = factor(
      name,
      levels = params_of_inter
    ),
    chain = factor(chain)
  ) %>%
  group_by(chain, name) %>%
  nest() %>%
  mutate(
    acf_result = map(data, ~ acf(.x$value, plot = FALSE)),
    acf_data = map(acf_result, ~ data.frame(
      lag = .$lag,
      acf = .$acf,
      ci = qnorm(0.975) / sqrt(.$n.used)
    ))
  ) %>%
  unnest(acf_data) %>%
  ungroup() %>%
  ggplot(
    aes(
      x = lag,
      y = acf,
      color = chain
    )
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  geom_hline(
    yintercept = 0.1,
    linetype = "dashed",
    color = "red"
  ) +
  geom_hline(
    yintercept = -0.1,
    linetype = "dashed",
    color = "red"
  ) +
  geom_segment(
    aes(
      xend = lag,
      yend = 0
    )
  ) +
  scale_color_paletteer_d("fishualize::Acanthurus_coeruleus") +
  facet_wrap(
    .~name,
    scales = "free_y"
  ) +
  labs(
    x = "Lag",
    y = "ACF",
    color = "Chain"
  ) +
  custom_theme +
  theme(
    axis.text.y = element_text(),
  )



eihr_h_ww_gq = rbind(
  eihr_h_ww_raw_gq %>%
    mutate(bayes = "Posterior"),
  eihr_h_ww_prior_gq %>%
    mutate(bayes = "Prior")
)
params_of_inter = c("E_init", "I_init", "H_init", 
                    "gamma", "nu", "epsilon", 
                    "rho_gene", "sigma_ww", "sigma_hosp",
                    "sigma_Rt", "sigma_w", "rt_init", "w_init")
hosp_ww_nt_plot = eihr_h_ww_gq %>%
  select(-chain, -iteration) %>%
  pivot_longer(
    cols = c(-bayes)
  ) %>%
  filter(
    name %in% params_of_inter
  ) %>%
  mutate(
    name = factor(
      name,
      levels = params_of_inter
    )
  ) %>%
  ggplot(
    aes(
      x = value,
      fill = bayes,
      color = bayes
    )
  ) +
  geom_density(
    color = "black",
    alpha = 0.6
  ) +
  geom_rug(
    sides = "b"
  ) +
  scale_color_paletteer_d("fishualize::Acanthurus_coeruleus") +
  scale_fill_paletteer_d("fishualize::Acanthurus_coeruleus") +
  facet_wrap(
    .~name,
    scales = "free"
  ) +
  labs(
    y = "Density",
    x = "Parameter"
  ) +
  custom_theme
hosp_ww_nt_plot


rt_plot = eihr_h_ww_raw_gq %>%
  select(-iteration, -chain) %>%
  pivot_longer(
    cols = everything()
  ) %>%
  filter(
    str_detect(name, "rt_vals") 
  ) %>%
  mutate(
    obstime = str_extract(
      name, 
      "(?<=\\[)\\d+(?=\\])"
    ),
    obstime = as.numeric(obstime),
    param = str_extract(name, "^[^\\[]+")
  ) %>% 
  select(
    #bayes, obstime, param, value
    obstime, param, value
  ) %>%
  #group_by(bayes, obstime, param) %>%
  group_by( obstime, param) %>%
  summarize(
    lower_50th = quantile(value, 0.25),
    lower_80th = quantile(value, 0.1),
    lower_95th = quantile(value, 0.025),
    upper_50th = quantile(value, 0.75),
    upper_80th = quantile(value, 0.9),
    upper_95th = quantile(value, 0.975),
    median = median(value)
  ) %>%
  slice(rep(row_number(), 7)) %>%
  arrange(
    obstime
  ) %>%
  ungroup() %>%
  #group_by(bayes, param) %>%
  group_by( param) %>%
  mutate(
    obstime = row_number(),
    param = case_when(
      param == "rt_vals" ~ "Effective Reproduction Number",
    )
  ) %>%
  #filter(bayes != "Prior") %>%
  ggplot() +
  geom_hline(
    aes(yintercept = ifelse(param == "Effective Reproduction Number", 1, NA)),
    color = "red",
    linetype = "dashed"
  ) +
  geom_line(
    aes(
      x = obstime,
      y = median
    ),
    color = "dodgerblue"
  ) +
  geom_ribbon(
    aes(
      x = obstime,
      ymin = lower_95th,
      ymax = upper_95th,
      #fill = bayes
    ),
    fill = "dodgerblue",
    alpha = 0.1
  ) +
  geom_ribbon(
    aes(
      x = obstime,
      ymin = lower_80th,
      ymax = upper_80th,
      #fill = bayes
    ),
    fill = "dodgerblue",
    alpha = 0.2
  ) +
  geom_ribbon(
    aes(
      x = obstime,
      ymin = lower_50th,
      ymax = upper_50th,
      #fill = bayes
    ),
    fill = "dodgerblue",
    alpha = 0.3
  ) +
  geom_line(
    data = df,
    aes(
      x = time,
      y = rt,
      color = " "
    )
  ) +
  scale_y_log10()+
  scale_color_manual(
    breaks = c(" "),
    values = c("black")
  ) +
  scale_fill_paletteer_d("fishualize::Acanthurus_coeruleus") +
  # facet_wrap(
  #   param~.,
  #   scales = "free",
  #   ncol = 1
  # ) +
  labs(
    title = "Effective Reproduction Number Inference",
    y = "Rt",
    x = "Time",
    fill = "Distribution Type - 95th QI",
    color = "Actual Values"
  ) +
  #custom_theme +
  theme_bw() +
  theme(axis.text.y = element_text()) #+
#scale_y_log10()


wt_plot = eihr_h_ww_gq %>%
  select(-iteration, -chain) %>%
  pivot_longer(
    cols = -bayes
  ) %>%
  filter(
    str_detect(name, "w_t") 
  ) %>%
  mutate(
    obstime = str_extract(
      name, 
      "(?<=\\[)\\d+(?=\\])"
    ),
    obstime = as.numeric(obstime),
    param = str_extract(name, "^[^\\[]+")
  ) %>% 
  select(
    bayes, obstime, param, value
  ) %>%
  group_by(bayes, obstime, param) %>%
  summarize(
    lower_50th = quantile(value, 0.25),
    lower_80th = quantile(value, 0.1),
    lower_95th = quantile(value, 0.025),
    upper_50th = quantile(value, 0.75),
    upper_80th = quantile(value, 0.9),
    upper_95th = quantile(value, 0.975),
    median = median(value)
  ) %>%
  slice(rep(row_number(), 7)) %>%
  arrange(
    obstime
  ) %>%
  ungroup() %>%
  group_by(bayes, param) %>%
  mutate(
    obstime = row_number(),
    param = case_when(
      param == "w_t" ~ "Hospitalization Probability",
    )
  ) %>%
  filter(bayes != "Prior") %>%
  ggplot() +
  geom_line(
    aes(
      x = obstime,
      y = median
    ),
    color = "dodgerblue"
  ) +
  geom_ribbon(
    aes(
      x = obstime,
      ymin = lower_95th,
      ymax = upper_95th,
      fill = bayes
    ),
    alpha = 0.1
  ) +
  geom_ribbon(
    aes(
      x = obstime,
      ymin = lower_80th,
      ymax = upper_80th,
      fill = bayes
    ),
    alpha = 0.2
  ) +
  geom_ribbon(
    aes(
      x = obstime,
      ymin = lower_50th,
      ymax = upper_50th,
      fill = bayes
    ),
    alpha = 0.3
  ) +
  geom_hline(
    aes(color = " "),
    yintercept = 0.02,
  ) +
  scale_color_manual(
    breaks = c(" "),
    values = c("black")
  ) +
  scale_fill_paletteer_d("fishualize::Acanthurus_coeruleus") +
  facet_wrap(
    param~.,
    scales = "free",
    ncol = 1
  ) +
  labs(
    y = "wt",
    x = "Time",
    fill = "Distribution Type - 95th QI",
    color = "Actual Values"
  ) +
  custom_theme +
  theme(axis.text.y = element_text()) #+
#scale_y_log10()

tv_plots = (rt_plot / wt_plot +
  plot_layout(
    guides = "collect",
    axis_titles = "collect",
    axes = "collect"
  ) &
  theme(
    legend.position = "bottom"
  ))


i_ode_plot = eihr_h_ww_raw_gq %>%
  mutate(bayes = "Posterior") %>%
  filter(bayes == "Posterior") %>%
  select(-bayes) %>%
  pivot_longer(
    everything()
  ) %>%
  filter(
    str_detect(name, "^I\\[\\d+\\]$")
  ) %>%
  mutate(
    obstime = str_extract(
      name, 
      "(?<=\\[)\\d+(?=\\])"
    ),
    obstime = as.numeric(obstime)
  ) %>%
  select(-name) %>%
  group_by(obstime) %>%
  summarize(
    lower_50th = quantile(value, 0.25),
    lower_80th = quantile(value, 0.1),
    lower_95th = quantile(value, 0.025),
    upper_50th = quantile(value, 0.75),
    upper_80th = quantile(value, 0.9),
    upper_95th = quantile(value, 0.975),
    median = median(value)
  ) %>%
  arrange(
    as.numeric(obstime)
  ) %>%
  ggplot() +
  geom_line(
    data = df %>%
      rowwise() %>%
      mutate(total = sum(c_across(all_of(paste0("I", 1:7))), na.rm = TRUE)) %>%
      ungroup() %>%
      group_by(time) %>%
      summarise(actual_infections = sum(total)),
    aes(
      x = time,
      y = actual_infections,
    ),
    linetype = "dashed"
  ) +
  geom_point(
    data = df %>%
      rowwise() %>%
      mutate(total = sum(c_across(all_of(paste0("I", 1:7))), na.rm = TRUE)) %>%
      ungroup() %>%
      group_by(time) %>%
      summarise(actual_infections = sum(total)),
    aes(
      x = time,
      y = actual_infections,
    ),
    size = 2.5
  ) +
  geom_ribbon(
    aes(
      x = obstime,
      ymin = lower_50th,
      ymax = upper_50th
    ),
    fill = "dodgerblue",
    alpha = 0.35
  ) +
  geom_ribbon(
    aes(
      x = obstime,
      ymin = lower_80th,
      ymax = upper_80th
    ),
    fill = "dodgerblue",
    alpha = 0.25,
  ) +
  geom_ribbon(
    aes(
      x = obstime,
      ymin = lower_95th,
      ymax = upper_95th
    ),
    fill = "dodgerblue",
    alpha = 0.1
  ) +
  geom_line(
    aes(
      x = obstime,
      y = median,
    ),
    color = "dodgerblue"
  ) +
  scale_color_manual(
    breaks = c("Fit", "Eval"),
    values = c("black", "red")
  ) +
  scale_shape_manual(
    breaks = c("Fit", "Eval"),
    values = c(16, 1)
  ) +
  expand_limits(
    y = 0
  ) +
  labs(
    title = "ODE Cruves for I Compartment",
    y = "Infected",
    x = "Time",
  ) +
  theme_bw() +
  theme(axis.text.y = element_text())


e_ode_plot = eihr_h_ww_gq %>%
  filter(bayes == "Posterior") %>%
  select(-bayes) %>%
  pivot_longer(
    everything()
  ) %>%
  filter(
    str_detect(name, "^E\\[\\d+\\]$")
  ) %>%
  mutate(
    obstime = str_extract(
      name, 
      "(?<=\\[)\\d+(?=\\])"
    ),
    obstime = as.numeric(obstime)
  ) %>%
  select(-name) %>%
  group_by(obstime) %>%
  summarize(
    lower_50th = quantile(value, 0.25),
    lower_80th = quantile(value, 0.1),
    lower_95th = quantile(value, 0.025),
    upper_50th = quantile(value, 0.75),
    upper_80th = quantile(value, 0.9),
    upper_95th = quantile(value, 0.975),
    median = median(value)
  ) %>%
  arrange(
    as.numeric(obstime)
  ) %>%
  ggplot() +
  geom_line(
    data = df %>%
      rowwise() %>%
      mutate(total = sum(E, na.rm = TRUE)) %>%
      ungroup() %>%
      group_by(time) %>%
      summarise(actual_infections = sum(total)),
    aes(
      x = time,
      y = actual_infections,
    ),
    linetype = "dashed"
  ) +
  geom_point(
    data = df %>%
      rowwise() %>%
      mutate(total = sum(E, na.rm = TRUE)) %>%
      ungroup() %>%
      group_by(time) %>%
      summarise(actual_infections = sum(total)),
    aes(
      x = time,
      y = actual_infections,
    ),
    size = 2.5
  ) +
  geom_ribbon(
    aes(
      x = obstime,
      ymin = lower_50th,
      ymax = upper_50th
    ),
    fill = "dodgerblue",
    alpha = 0.35
  ) +
  geom_ribbon(
    aes(
      x = obstime,
      ymin = lower_80th,
      ymax = upper_80th
    ),
    fill = "dodgerblue",
    alpha = 0.25,
  ) +
  geom_ribbon(
    aes(
      x = obstime,
      ymin = lower_95th,
      ymax = upper_95th
    ),
    fill = "dodgerblue",
    alpha = 0.1
  ) +
  geom_line(
    aes(
      x = obstime,
      y = median,
    ),
    color = "dodgerblue"
  ) +
  expand_limits(
    y = 0
  ) +
  labs(
    title = "ODE Cruves for E Compartment",
    y = "Exposed",
    x = "Time",
  ) +
  custom_theme +
  theme(axis.text.y = element_text())



h_ode_plot = eihr_h_ww_gq %>%
  filter(bayes == "Posterior") %>%
  select(-bayes) %>%
  pivot_longer(
    everything()
  ) %>%
  filter(
    str_detect(name, "^H\\[\\d+\\]$")
  ) %>%
  mutate(
    obstime = str_extract(
      name, 
      "(?<=\\[)\\d+(?=\\])"
    ),
    obstime = as.numeric(obstime)
  ) %>%
  select(-name) %>%
  group_by(obstime) %>%
  summarize(
    lower_50th = quantile(value, 0.25),
    lower_80th = quantile(value, 0.1),
    lower_95th = quantile(value, 0.025),
    upper_50th = quantile(value, 0.75),
    upper_80th = quantile(value, 0.9),
    upper_95th = quantile(value, 0.975),
    median = median(value)
  ) %>%
  arrange(
    as.numeric(obstime)
  ) %>%
  ggplot() +
  geom_line(
    data = df %>%
      rowwise() %>%
      mutate(total = sum(c_across(all_of(paste0("H", 2:7))), na.rm = TRUE)) %>%
      ungroup() %>%
      group_by(time) %>%
      summarise(actual_infections = sum(total)),
    aes(
      x = time,
      y = actual_infections,
    ),
    linetype = "dashed"
  ) +
  geom_point(
    data = df %>%
      rowwise() %>%
      mutate(total = sum(c_across(all_of(paste0("H", 2:7))), na.rm = TRUE)) %>%
      ungroup() %>%
      group_by(time) %>%
      summarise(actual_infections = sum(total)),
    aes(
      x = time,
      y = actual_infections,
    ),
    size = 2.5
  ) +
  geom_ribbon(
    aes(
      x = obstime,
      ymin = lower_50th,
      ymax = upper_50th
    ),
    fill = "dodgerblue",
    alpha = 0.35
  ) +
  geom_ribbon(
    aes(
      x = obstime,
      ymin = lower_80th,
      ymax = upper_80th
    ),
    fill = "dodgerblue",
    alpha = 0.25,
  ) +
  geom_ribbon(
    aes(
      x = obstime,
      ymin = lower_95th,
      ymax = upper_95th
    ),
    fill = "dodgerblue",
    alpha = 0.1
  ) +
  geom_line(
    aes(
      x = obstime,
      y = median,
    ),
    color = "dodgerblue"
  ) +
  scale_color_manual(
    breaks = c("Fit", "Eval"),
    values = c("black", "red")
  ) +
  scale_shape_manual(
    breaks = c("Fit", "Eval"),
    values = c(16, 1)
  ) +
  expand_limits(
    y = 0
  ) +
  labs(
    title = "ODE Cruves for H Compartment",
    y = "Hospitalized",
    x = "Time",
  ) +
  custom_theme +
  theme(axis.text.y = element_text())


ode_plots = e_ode_plot + i_ode_plot + h_ode_plot




ode_plots / pp_plots

hosp_ww_nt_plot + tv_plots +
  plot_layout(
    widths = c(1,2)
  )

ww_data_plot / hosp_data_plot / rt_plot + 
  plot_layout(
    guides = "collect",
    axes = "collect"
  ) & 
  plot_annotation(
    title = "Posterior Predictive"
  ) 


acf_plot + 
  (trace_plot 
  ) +
  plot_layout(
    guides = "collect"
  ) &
  theme(
    legend.position = "bottom"
  )



ww_pp_plot / rt_plot / i_ode_plot +
  plot_layout(
    guides = "collect"
  ) &
  plot_annotation(
    title = "Fits using EIHR-h-ww Model"
  ) &
  theme(legend.position = "bottom")
