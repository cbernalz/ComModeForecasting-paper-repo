library(tidyverse)
library(here)
library(patchwork)
library(ggh4x)
library(viridis)
library(scales)

## Run Julia code in julia/an-illustrative-example/*.jl

## Reading data
hosp_data = read_csv(
  here(
    "data/an-illustrative-example",
    "ca-prepped-hosp-data.csv"
  )
)
ww_data = read_csv(
  here(
    "data/an-illustrative-example",
    "ca-prepped-ww-data.csv"
  )
) %>%
  mutate(date = as.Date(date))


## Reading result
pp_hosp_only = read_csv(
  here(
    "results/an-illustrative-example",
    "hosp-only/raw",
    "pp.csv"
  )
)
pp_hosp_ww = read_csv(
  here(
    "results/an-illustrative-example",
    "hosp-ww/raw",
    "pp.csv"
  )
)
gq_post_hosp_only = read_csv(
  here(
    "results/an-illustrative-example/hosp-only/raw/",
    "gq.csv"
  )
) %>% mutate(bayes = "posterior")
gq_prior_hosp_only = read_csv(
  here(
    "results/an-illustrative-example/hosp-only/priors/",
    "gq.csv"
  )
) %>% mutate(bayes = "prior")
gq_hosp_only = rbind(
  gq_prior_hosp_only,
  gq_post_hosp_only
)
gq_post_hosp_ww = read_csv(
  here(
    "results/an-illustrative-example/hosp-ww/raw/",
    "gq.csv"
  )
) %>% mutate(bayes = "posterior")
gq_prior_hosp_ww = read_csv(
  here(
    "results/an-illustrative-example/hosp-ww/priors/",
    "gq.csv"
  )
) %>% mutate(bayes = "prior")
gq_hosp_ww = rbind(
  gq_prior_hosp_ww,
  gq_post_hosp_ww
)


## Nontime-varying parameters
#Hosp-only :: E_init, I_init, H_init, gamma, nu, epsilon, sigma_hosp, w_init
#Hosp-ww :: E_init, I_init, H_init, gamma, nu, epsilon, rho, sigma_ww, sigma_hosp
params_of_inter = c("E_init", "I_init", "H_init", 
                    "gamma", "nu", "epsilon", 
                    "sigma_hosp", "w",
                    "sigma_Rt", "rt_init")
hosp_only_nt_plot = gq_hosp_only %>%
  select(-chain, -iteration) %>%
  pivot_longer(
    cols = -c(bayes)
  ) %>%
  filter(
    name %in% params_of_inter
  ) %>%
  mutate(
    name = factor(
      name,
      levels = params_of_inter
    ),
    bayes = case_when(
      bayes == "prior" ~ "Prior",
      bayes == "posterior" ~ "Posterior"
    ),
    bayes = factor(bayes, levels = c("Prior", "Posterior"))
  ) %>%
  ggplot(
    aes(
      x = value,
      fill = bayes
    )
  ) +
  geom_density(
    color = "black",
    alpha = 0.8
  ) +
  geom_rug(
    aes(color = bayes),
    sides = "b",
    #linewidth = 0.25
  ) +
  facet_wrap(
    .~name,
    scales = "free"
  ) +
  scale_color_viridis(
    discrete=TRUE,
    option="plasma"
  ) +
  scale_fill_viridis(
    discrete=TRUE,
    option="plasma"
  ) +
  labs(
    #title = "Posterior and Prior for Nontime-varying Parameters",
    title = "EIHR-h model",
    y = "Density",
    x = "Parameter",
    color = "Distribution Type",
    fill = "Distribution Type"
  ) +
  theme_bw() +
  theme(
    #axis.text.x = element_text(angle = 45, hjust=1),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    #plot.background = element_rect(fill = "whitesmoke"),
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

params_of_inter = c("E_init", "I_init", "H_init", 
                    "gamma", "nu", "epsilon", 
                    "rho", "sigma_ww", "sigma_hosp",
                    "sigma_Rt", "sigma_w", "rt_init", "w_init")
hosp_ww_nt_plot = gq_hosp_ww %>%
  select(-chain, -iteration) %>%
  pivot_longer(
    cols = -c(bayes)
  ) %>%
  filter(
    name %in% params_of_inter
  ) %>%
  mutate(
    name = factor(
      name,
      levels = params_of_inter
    ),
    bayes = case_when(
      bayes == "prior" ~ "Prior",
      bayes == "posterior" ~ "Posterior"
    ),
    bayes = factor(bayes, levels = c("Prior", "Posterior"))
  ) %>%
  ggplot(
    aes(
      x = value,
      fill = bayes
    )
  ) +
  geom_density(
    color = "black",
    alpha = 0.8
  ) +
  geom_rug(
    aes(color = bayes),
    sides = "b",
    #linewidth = 0.25
  ) +
  facet_wrap(
    .~name,
    scales = "free"
  ) +
  scale_color_viridis(
    discrete=TRUE,
    option="plasma"
  ) +
  scale_fill_viridis(
    discrete=TRUE,
    option="plasma"
  ) +
  labs(
    #title = "Posterior and Prior for Nontime-varying Parameters",
    title = "EIHR-h-ww model",
    y = "Density",
    x = "Parameter",
    color = "Distribution Type",
    fill = "Distribution Type"
  ) +
  theme_bw() +
  theme(
    #axis.text.x = element_text(angle = 45, hjust=1),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    #plot.background = element_rect(fill = "whitesmoke"),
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

nt_plot = hosp_ww_nt_plot / hosp_only_nt_plot +
  plot_layout(
    guides = "collect"
  ) &
  plot_annotation(
    title = "Prior and Posterior Distributions for Scalar Parameters",
    theme = theme(
      plot.title = element_text(face = "bold", size = 25)
    )
  ) &
  theme(
    legend.position = "bottom",
    legend.box.background = element_rect(fill = "white"),
    #plot.background = element_rect(fill = "whitesmoke"),
    legend.text = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    text = element_text(size = 18)
  )
nt_plot

# Time-varying parameters - Rt
hosp_ww_rt_plot = gq_hosp_ww %>%
  select(
    -iteration, -chain
  ) %>%
  pivot_longer(
    cols = -c(bayes)
  ) %>%
  filter(
    str_detect(name, "rt_vals")
  ) %>%
  mutate(
    obstime = sub(
      "rt_vals.(\\d+).",
      "\\1",
      name
    )
  ) %>%
  select(
    value, obstime, bayes
  ) %>%
  group_by(
    obstime, bayes
  ) %>%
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
    as.numeric(obstime)
  ) %>%
  filter(
    obstime != 1
  ) %>%
  group_by(bayes) %>%
  mutate(
    date = seq.Date(
      from = as.Date("2024-11-06") - 3, 
      to = as.Date("2025-02-26") + 3, 
      by = "day"
    ),
    bayes = case_when(
      bayes == "prior" ~ "Prior",
      bayes == "posterior" ~ "Posterior"
    ),
    bayes = factor(bayes, levels = c("Prior", "Posterior"))
  ) %>%
  ggplot() +
  geom_hline(
    yintercept = 1,
    color = "red",
    linetype = "dashed"
  ) +
  geom_ribbon(
    aes(
      x = date,
      ymin = lower_95th,
      ymax = upper_95th,
      fill = bayes
    ),
    alpha = 0.3
  ) +
  geom_line(
    aes(
      x = date,
      y = median,
      color = bayes
    )
  ) +
  coord_cartesian(
    ylim = c(0.8, 1.5)
  ) +
  scale_y_log10() +
  scale_x_date( 
    date_breaks = "1 month", 
    date_labels =  "%b %Y"
  ) +
  scale_color_viridis(
    discrete=TRUE,
    option="plasma"
  ) +
  scale_fill_viridis(
    discrete=TRUE,
    option="plasma"
  ) +
  labs(
    #title = "Posterior and Prior for Nontime-varying Parameters",
    title = "EIHR-h-ww model",
    y = "Rt",
    x = "Date",
    color = "Distribution Type",
    fill = "Distribution Type"
  ) +
  theme_bw() +
  theme(
    #axis.text.x = element_text(angle = 45, hjust=1),
    #axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    #plot.background = element_rect(fill = "whitesmoke"),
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
hosp_only_rt_plot = gq_hosp_only %>%
  select(
    -iteration, -chain
  ) %>%
  pivot_longer(
    cols = -c(bayes)
  ) %>%
  filter(
    str_detect(name, "rt_vals")
  ) %>%
  mutate(
    obstime = sub(
      "rt_vals.(\\d+).",
      "\\1",
      name
    )
  ) %>%
  select(
    value, obstime, bayes
  ) %>%
  group_by(
    obstime, bayes
  ) %>%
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
    as.numeric(obstime)
  ) %>%
  filter(
    obstime != 1
  ) %>%
  group_by(bayes) %>%
  mutate(
    date = seq.Date(
      from = as.Date("2024-11-06") - 3, 
      to = as.Date("2025-02-26") + 3, 
      by = "day"
    ),
    bayes = case_when(
      bayes == "prior" ~ "Prior",
      bayes == "posterior" ~ "Posterior"
    ),
    bayes = factor(bayes, levels = c("Prior", "Posterior"))
  ) %>%
  ggplot() +
  geom_hline(
    yintercept = 1,
    color = "red",
    linetype = "dashed"
  ) +
  geom_ribbon(
    aes(
      x = date,
      ymin = lower_95th,
      ymax = upper_95th,
      fill = bayes
    ),
    alpha = 0.3
  ) +
  geom_line(
    aes(
      x = date,
      y = median,
      color = bayes
    )
  ) +
  coord_cartesian(
    ylim = c(0.8, 1.5)
  ) +
  scale_y_log10() +
  scale_x_date( 
    date_breaks = "1 month", 
    date_labels =  "%b %Y"
  ) +
  scale_color_viridis(
    discrete=TRUE,
    option="plasma"
  ) +
  scale_fill_viridis(
    discrete=TRUE,
    option="plasma"
  ) +
  labs(
    #title = "Posterior and Prior for Nontime-varying Parameters",
    title = "EIHR-h model",
    y = "Rt",
    x = "Date",
    color = "Distribution Type",
    fill = "Distribution Type"
  ) +
  theme_bw() +
  theme(
    #axis.text.x = element_text(angle = 45, hjust=1),
    #axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    #plot.background = element_rect(fill = "whitesmoke"),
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
rt_plot = hosp_ww_rt_plot / hosp_only_rt_plot +
  plot_layout(
    guides = "collect",
  ) &
  plot_annotation(
    title = "Posterior and Prior for Effective Reproduction Number",
    theme = theme(
      plot.title = element_text(face = "bold", size = 25)
    )
  ) &
  theme(
    legend.position = "bottom",
    legend.box.background = element_rect(fill = "white"),
    #plot.background = element_rect(fill = "whitesmoke"),
    legend.text = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    text = element_text(size = 18)
  )
rt_plot


## Time-varying parameters - Rt model comparison
subset_hosp_ww_rt_df = gq_hosp_ww %>%
  select(
    -iteration, -chain
  ) %>%
  pivot_longer(
    cols = -c(bayes)
  ) %>%
  filter(
    str_detect(name, "rt_vals")
  ) %>%
  mutate(
    obstime = sub(
      "rt_vals.(\\d+).",
      "\\1",
      name
    )
  ) %>%
  select(
    value, obstime, bayes
  ) %>%
  group_by(
    obstime, bayes
  ) %>%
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
    as.numeric(obstime)
  ) %>%
  filter(
    obstime != 1
  ) %>%
  group_by(bayes) %>%
  mutate(
    date = seq.Date(
      from = as.Date("2024-11-06") - 3, 
      to = as.Date("2025-02-26") + 3, 
      by = "day"
    ),
    bayes = case_when(
      bayes == "prior" ~ "Prior",
      bayes == "posterior" ~ "Posterior"
    ),
    bayes = factor(bayes, levels = c("Prior", "Posterior")),
    model = "EIHR-h-ww"
  ) %>%
  filter(
    bayes == "Posterior"
  )
subset_hosp_only_rt_df = gq_hosp_only %>%
  select(
    -iteration, -chain
  ) %>%
  pivot_longer(
    cols = -c(bayes)
  ) %>%
  filter(
    str_detect(name, "rt_vals")
  ) %>%
  mutate(
    obstime = sub(
      "rt_vals.(\\d+).",
      "\\1",
      name
    )
  ) %>%
  select(
    value, obstime, bayes
  ) %>%
  group_by(
    obstime, bayes
  ) %>%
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
    as.numeric(obstime)
  ) %>%
  filter(
    obstime != 1
  ) %>%
  group_by(bayes) %>%
  mutate(
    date = seq.Date(
      from = as.Date("2024-11-06") - 3, 
      to = as.Date("2025-02-26") + 3, 
      by = "day"
    ),
    bayes = case_when(
      bayes == "prior" ~ "Prior",
      bayes == "posterior" ~ "Posterior"
    ),
    bayes = factor(bayes, levels = c("Prior", "Posterior")),
    model = "EIHR-h"
  ) %>%
  filter(
    bayes == "Posterior"
  )
subset_rt_df = rbind(
  subset_hosp_ww_rt_df,
  subset_hosp_only_rt_df
)
rt_model_comp_plot = ggplot(
  subset_rt_df %>% filter(date <= as.Date("2025-02-26"))
  ) +
  geom_hline(
    yintercept = 1,
    color = "black",
    linetype = "dashed"
  ) +
  geom_ribbon(
    aes(
      x = date,
      ymin = lower_95th,
      ymax = upper_95th,
      fill = model
    ),
    alpha = 0.3
  ) +
  geom_line(
    aes(
      x = date,
      y = median,
      color = model
    )
  ) +
  # geom_vline(
  #   xintercept = as.Date("2025-02-26")
  # ) +
  # geom_label(
  #   aes(
  #     x = as.Date("2024-12-15"), 
  #     y = 0.85, 
  #     label = "Fit Period"
  #   ), 
  #   fontface = "bold", 
  #   inherit.aes = FALSE
  # ) +
  scale_y_log10() +
  scale_x_date( 
    date_breaks = "1 month", 
    date_labels =  "%b %Y"
  ) +
  scale_fill_manual(
    breaks = c("EIHR-h-ww", "EIHR-h"),
    values = c("dodgerblue", "salmon")
  ) +
  scale_color_manual(
    breaks = c("EIHR-h-ww", "EIHR-h"),
    values = c("dodgerblue", "salmon")
  ) +
  labs(
    title = "Effective Reproduction Number",
    y = "Rt",
    x = "Date",
    color = "Model",
    fill = "Model"
  ) +
  theme_bw() +
  theme(
    #axis.text.x = element_text(angle = 45, hjust=1),
    #axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    #plot.background = element_rect(fill = "whitesmoke"),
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
rt_model_comp_plot


## Latent Curves - ODE Solutions
subset_hosp_ww_ode_df = gq_hosp_ww %>%
  filter(
    bayes == "posterior"
  ) %>%
  select(-iteration, -chain, -bayes) %>%
  pivot_longer(
    everything()
  ) %>%
  filter(
    str_detect(name, "^I\\[\\d+\\]$") | 
      str_detect(name, "^E\\[\\d+\\]$") | 
      str_detect(name, "^H\\[\\d+\\]$")
  ) %>%
  mutate(
    obstime = str_extract(name, "(?<=\\[)\\d+(?=\\])"),
    obstime = as.numeric(obstime),
    ode_curve = str_extract(name, "^[^\\[]+")
  ) %>%
  select(-name) %>%
  group_by(obstime, ode_curve) %>%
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
  mutate(
    model = "EIHR-h-ww"
  )
subset_hosp_only_ode_df = gq_hosp_only %>%
  filter(
    bayes == "posterior"
  ) %>%
  select(-iteration, -chain, -bayes) %>%
  pivot_longer(
    everything()
  ) %>%
  filter(
    str_detect(name, "^I\\[\\d+\\]$") | 
      str_detect(name, "^E\\[\\d+\\]$") | 
      str_detect(name, "^H\\[\\d+\\]$")
  ) %>%
  mutate(
    obstime = str_extract(name, "(?<=\\[)\\d+(?=\\])"),
    obstime = as.numeric(obstime),
    ode_curve = str_extract(name, "^[^\\[]+")
  ) %>%
  select(-name) %>%
  group_by(obstime, ode_curve) %>%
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
  mutate(
    model = "EIHR-h"
  )
subset_ode_df = rbind(
  subset_hosp_ww_ode_df,
  subset_hosp_only_ode_df
) %>%
  group_by(ode_curve, model) %>%
  mutate(
    date = seq.Date(
      from = as.Date("2024-11-03"), 
      to = as.Date("2025-03-12"), 
      by = "day"
    )
  )
ode_plot = ggplot(subset_ode_df) +
  geom_ribbon(
    aes(
      x = date,
      ymin = lower_50th,
      ymax = upper_50th,
      fill = model
    ),
    alpha = 0.35
  ) +
  geom_ribbon(
    aes(
      x = date,
      ymin = lower_80th,
      ymax = upper_80th,
      fill = model
    ),
    alpha = 0.25,
  ) +
  geom_ribbon(
    aes(
      x = date,
      ymin = lower_95th,
      ymax = upper_95th,
      fill = model
    ),
    alpha = 0.1
  ) +
  geom_line(
    aes(
      x = date,
      y = median,
      color = model
    ),
  ) +
  geom_vline(
    xintercept = as.Date("2025-02-26"),
    linetype = "dashed"
  ) +
  scale_x_date( 
    date_breaks = "1 month", 
    date_labels =  "%b %Y"
  ) +
  scale_fill_manual(
    breaks = c("EIHR-h-ww", "EIHR-h"),
    values = c("dodgerblue", "salmon")
  ) +
  scale_color_manual(
    breaks = c("EIHR-h-ww", "EIHR-h"),
    values = c("dodgerblue", "salmon")
  ) +
  facet_wrap(
    ode_curve~.,
    scales = "free"
  ) +
  expand_limits(
    y = 0
  ) +
  labs(
    title = "ODE Cruves for E, I, H Compartments",
    y = "Compartment Count",
    x = "Date",
    fill = "Model",
    color = "Model"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust=1),
    #axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    #plot.background = element_rect(fill = "whitesmoke"),
    strip.background = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA),
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.text = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    legend.position = "bottom",
    text = element_text(size = 18)
  )
ode_plot

## Posterior Predictives - Wastewater
ww_pp_plot = pp_hosp_ww %>%
  select(-iteration, -chain) %>%
  pivot_longer(
    everything()
  ) %>%
  filter(
    str_detect(name, "data_wastewater")
  ) %>%
  mutate(
    obstime = str_extract(
      name, 
      "(?<=\\[)\\d+(?=\\])"
    ),
    obstime = as.numeric(obstime)
  ) %>%
  select(
    -name
  ) %>%
  group_by(
    obstime
  ) %>%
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
  mutate(
    date = c(
      ww_data$date[1:83],
      seq.Date(
        from = as.Date("2025-02-27"), 
        to = as.Date("2025-03-12"), 
        by = "day"
      )
    ),
    model = "EIHR-h-ww"
  ) %>%
  ggplot() +
  # geom_ribbon(
  #   aes(
  #     x = date,
  #     ymin = lower_50th,
  #     ymax = upper_50th,
  #     fill = model
  #   ),
  #   alpha = 0.35
  # ) +
  # geom_ribbon(
  #   aes(
  #     x = date,
  #     ymin = lower_80th,
  #     ymax = upper_80th,
  #     fill = model
  #   ),
  #   alpha = 0.25,
  # ) +
  geom_ribbon(
    aes(
      x = date,
      ymin = lower_95th,
      ymax = upper_95th,
      fill = model
    ),
    alpha = 0.3
  ) +
  geom_line(
    aes(
      x = date,
      y = median,
      color = model
    ),
  ) +
  geom_line(
    data = ww_data %>% filter(period=="Fit"),
    aes(
      x = date,
      y = log_conc
    ),
    color = "black"
  ) +
  geom_point(
    data = ww_data %>% filter(period=="Fit"),
    aes(
      x = date,
      y = log_conc,
      shape = "Fit"
    ),
    color = "black",
    size = 2.5
  ) +
  geom_point(
    data = ww_data %>% filter(period=="Forecast"),
    aes(
      x = date,
      y = log_conc,
      shape = "Forecast"
    ),
    color = "red",
    size = 2.5
  ) +
  geom_vline(
    xintercept = as.Date("2025-02-26"),
    linetype = "dashed"
  ) +
  scale_x_date( 
    date_breaks = "1 month", 
    date_labels =  "%b %Y"
  ) +
  scale_fill_manual(
    breaks = c("EIHR-h-ww"),
    values = c("dodgerblue")
  ) +
  scale_color_manual(
    breaks = c("EIHR-h-ww"),
    values = c("dodgerblue")
  ) +
  scale_shape_manual(
    breaks = c("Fit", "Forecast"),
    values = c(16, 1)
  ) +
  labs(
    title = "Viral RNA Conc.",
    y = "Log Conc",
    x = "Date",
    fill = "Model",
    color = "Model",
    shape = "Period"
  ) +
  theme_bw() +
  theme(
    #axis.text.x = element_text(angle = 45, hjust=1),
    #axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    #plot.background = element_rect(fill = "whitesmoke"),
    strip.background = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA),
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.text = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    legend.position = "bottom",
    text = element_text(size = 18)
  )
ww_pp_plot



## Posterior Predictives - Hospitalizations
subset_hosp_ww_pp_hosp_df = pp_hosp_ww %>%
  select(-iteration, -chain) %>%
  pivot_longer(
    everything()
  ) %>%
  filter(
    str_detect(name, "data_hosp")
  ) %>%
  mutate(
    obstime = str_extract(
      name, 
      "(?<=\\[)\\d+(?=\\])"
    ),
    obstime = as.numeric(obstime)
  ) %>%
  select(
    -name
  ) %>%
  group_by(
    obstime
  ) %>%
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
  mutate(
    date = c(
      hosp_data$date[1:17],
      seq.Date(
        from = as.Date("2025-02-27"), 
        to = as.Date("2025-03-12"), 
        by = "day"
      )
    ),
    model = "EIHR-h-ww"
  ) 
subset_hosp_only_pp_hosp_df = pp_hosp_only %>%
  select(-iteration, -chain) %>%
  pivot_longer(
    everything()
  ) %>%
  filter(
    str_detect(name, "data_hosp")
  ) %>%
  mutate(
    obstime = str_extract(
      name, 
      "(?<=\\[)\\d+(?=\\])"
    ),
    obstime = as.numeric(obstime)
  ) %>%
  select(
    -name
  ) %>%
  group_by(
    obstime
  ) %>%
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
  mutate(
    date = c(
      hosp_data$date[1:17],
      seq.Date(
        from = as.Date("2025-02-27"), 
        to = as.Date("2025-03-12"), 
        by = "day"
      )
    ),
    model = "EIHR-h"
  ) 
hosp_pp_plot = rbind(
  subset_hosp_only_pp_hosp_df,
  subset_hosp_ww_pp_hosp_df
) %>%
  ggplot() +
  # geom_ribbon(
  #   aes(
  #     x = date,
  #     ymin = lower_50th,
  #     ymax = upper_50th,
  #     fill = model
  #   ),
  #   alpha = 0.35
  # ) +
  # geom_ribbon(
  #   aes(
  #     x = date,
  #     ymin = lower_80th,
  #     ymax = upper_80th,
  #     fill = model
  #   ),
  #   alpha = 0.25,
  # ) +
  geom_ribbon(
    aes(
      x = date,
      ymin = lower_95th,
      ymax = upper_95th,
      fill = model
    ),
    #alpha = 0.1
    alpha = .35
  ) +
  geom_line(
    aes(
      x = date,
      y = median,
      color = model
    ),
  ) +
  geom_line(
    data = hosp_data %>% filter(period=="Fit"),
    aes(
      x = date,
      y = hospitalized_covid_patients
    ),
    color = "black"
  ) +
  geom_point(
    data = hosp_data %>% filter(period=="Fit"),
    aes(
      x = date,
      y = hospitalized_covid_patients,
      shape = "Fit"
    ),
    color = "black",
    size = 2.5
  ) +
  geom_point(
    data = hosp_data %>% filter(period=="Forecast"),
    aes(
      x = date,
      y = hospitalized_covid_patients,
      shape = "Forecast"
    ),
    color = "red",
    size = 2.5
  ) +
  geom_vline(
    xintercept = as.Date("2025-02-26"),
    linetype = "dashed"
  ) +
  scale_x_date( 
    date_breaks = "1 month", 
    date_labels =  "%b %Y"
  ) +
  scale_fill_manual(
    breaks = c("EIHR-h-ww", "EIHR-h"),
    values = c("dodgerblue", "salmon")
  ) +
  scale_color_manual(
    breaks = c("EIHR-h-ww", "EIHR-h"),
    values = c("dodgerblue", "salmon")
  ) +
  scale_shape_manual(
    breaks = c("Fit", "Forecast"),
    values = c(16, 1)
  ) +
  labs(
    title = "Number of Hospital Beds used by Patients Infected with Pathogen",
    subtitle = "95th QI",
    y = "Number of Hospital Beds",
    x = "Date",
    fill = "Model",
    color = "Model",
    shape = "Period"
  ) +
  theme_bw() +
  theme(
    #axis.text.x = element_text(angle = 45, hjust=1),
    #axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    #plot.background = element_rect(fill = "whitesmoke"),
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
hosp_pp_plot


## Posterior Predictives - Hospitalizations
subset_hosp_ww_pp_hosp_df = pp_hosp_ww %>%
  select(-iteration, -chain) %>%
  pivot_longer(
    everything()
  ) %>%
  filter(
    str_detect(name, "data_hosp")
  ) %>%
  mutate(
    obstime = str_extract(
      name, 
      "(?<=\\[)\\d+(?=\\])"
    ),
    obstime = as.numeric(obstime)
  ) %>%
  select(
    -name
  ) %>%
  group_by(
    obstime
  ) %>%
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
  mutate(
    date = c(
      hosp_data$date[1:17],
      seq.Date(
        from = as.Date("2025-02-27"), 
        to = as.Date("2025-03-12"), 
        by = "day"
      )
    ),
    model = "EIHR-h-ww"
  ) 
subset_hosp_only_pp_hosp_df = pp_hosp_only %>%
  select(-iteration, -chain) %>%
  pivot_longer(
    everything()
  ) %>%
  filter(
    str_detect(name, "data_hosp")
  ) %>%
  mutate(
    obstime = str_extract(
      name, 
      "(?<=\\[)\\d+(?=\\])"
    ),
    obstime = as.numeric(obstime)
  ) %>%
  select(
    -name
  ) %>%
  group_by(
    obstime
  ) %>%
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
  mutate(
    date = c(
      hosp_data$date[1:17],
      seq.Date(
        from = as.Date("2025-02-27"), 
        to = as.Date("2025-03-12"), 
        by = "day"
      )
    ),
    model = "EIHR-h"
  ) 
hosp_pp_plot = rbind(
  subset_hosp_only_pp_hosp_df,
  subset_hosp_ww_pp_hosp_df
) %>%
  ggplot() +
  # geom_ribbon(
  #   aes(
  #     x = date,
  #     ymin = lower_50th,
  #     ymax = upper_50th,
  #     fill = model
  #   ),
  #   alpha = 0.35
  # ) +
  # geom_ribbon(
  #   aes(
  #     x = date,
  #     ymin = lower_80th,
  #     ymax = upper_80th,
  #     fill = model
  #   ),
  #   alpha = 0.25,
  # ) +
  geom_ribbon(
    aes(
      x = date,
      ymin = lower_95th,
      ymax = upper_95th,
      fill = model
    ),
    #alpha = 0.1
    alpha = .35
  ) +
  geom_line(
    aes(
      x = date,
      y = median,
      color = model
    ),
  ) +
  geom_line(
    data = hosp_data %>% filter(period=="Fit"),
    aes(
      x = date,
      y = hospitalized_covid_patients
    ),
    color = "black"
  ) +
  geom_point(
    data = hosp_data %>% filter(period=="Fit"),
    aes(
      x = date,
      y = hospitalized_covid_patients,
      shape = "Fit"
    ),
    color = "black",
    size = 2.5
  ) +
  geom_point(
    data = hosp_data %>% filter(period=="Forecast"),
    aes(
      x = date,
      y = hospitalized_covid_patients,
      shape = "Forecast"
    ),
    color = "red",
    size = 2.5
  ) +
  geom_vline(
    xintercept = as.Date("2025-02-26"),
    linetype = "dashed"
  ) +
  scale_y_continuous(labels = label_number()) +
  scale_x_date( 
    date_breaks = "1 month", 
    date_labels =  "%b %Y"
  ) +
  scale_fill_manual(
    breaks = c("EIHR-h-ww", "EIHR-h"),
    values = c("dodgerblue", "salmon")
  ) +
  scale_color_manual(
    breaks = c("EIHR-h-ww", "EIHR-h"),
    values = c("dodgerblue", "salmon")
  ) +
  scale_shape_manual(
    breaks = c("Fit", "Forecast"),
    values = c(16, 1)
  ) +
  labs(
    title = "Hospital Beds Forecasts",
    y = "Hospital Beds",
    x = "Date",
    fill = "Model",
    color = "Model",
    shape = "Period"
  ) +
  theme_bw() +
  theme(
    #axis.text.x = element_text(angle = 45, hjust=1),
    #axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    #plot.background = element_rect(fill = "whitesmoke"),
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
hosp_pp_plot


## One figure for results section
main_result_fig = (rt_model_comp_plot + 
    guides(
      color = "none",
      fill = "none"
    ) +
    coord_cartesian(
      xlim = c(as.Date("2024-11-06"), as.Date("2025-03-12"))
    ) +
    theme(axis.title.x = element_blank())) / (
      hosp_pp_plot + 
        #guides(
        #  color = "none",
        #  fill = "none",
        #  shape = "none"
        #) +
          coord_cartesian(
            xlim = c(as.Date("2024-11-06"), as.Date("2025-03-12"))
          )#+
        #theme(axis.title.x = element_blank())
      ) / (
            ww_pp_plot +
              guides(
                color = "none",
                fill = "none"
              ) +
              coord_cartesian(
                xlim = c(as.Date("2024-11-06"), as.Date("2025-03-12"))
              )+
              theme(axis.title.x = element_blank())
            )+
  plot_layout(
    guides = "collect",
    ncol=3
  ) &
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1),
    text = element_text(size = 28))
main_result_fig

