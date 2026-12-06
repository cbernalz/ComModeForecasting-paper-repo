library(tidyverse)
library(here)
library(patchwork)
library(ggh4x)


## Reading in tuning period posteriors for noise parameters
nonrep_samples = read_csv(
  here(
    "results/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/tuning-spline-results-post-samples.csv"
  )
)
rep_samples = read_csv(
  here(
    "results/rtf-covid-19-ca/hosp-prev/required-reporting-period/tuning-spline-results-post-samples.csv"
  )
)

## Plot
df = rbind(
  nonrep_samples %>%
    mutate(period = "Nonrequired"),
  rep_samples %>%
    mutate(period = "Required")
)
medians_df = df %>% 
  group_by(period, param, county) %>%
  summarise(
    median_value = median(value)
  ) %>%
  ungroup()

df$param = recode(
  df$param,
  "sigma_ww"   = "sigma[ww]",
  "sigma_hosp" = "sigma[hosp]"
)
medians_df$param = recode(
  medians_df$param,
  "sigma_ww"   = "sigma[ww]",
  "sigma_hosp" = "sigma[hosp]"
)
# Hosp
ggplot(
  df,
  aes(
    x = value,
    fill = period
  )
) +
  geom_vline(
    data = medians_df,
    aes(
      xintercept = median_value,
      color = period
    ),
    linetype = "dashed",
    size = 0.75
  ) +
  geom_density(
    color = "black",
    alpha = 0.4
  ) +
  scale_color_manual(
    values = c(
      "Nonrequired" = "#1f77b4",
      "Required"    = "#ff7f0e"
    )
  ) +
  scale_fill_manual(
    values = c(
      "Nonrequired" = "#1f77b4",
      "Required"    = "#ff7f0e"
    )
  ) +
  facet_grid2(
    county ~ param,
    scales = "free",
    independent = "y",
    labeller = labeller(param = label_parsed)
  ) +
  labs(
    title = "Posterior Distributions for Noise Parameters in Tuning Period",
    x = "Value",
    y = "Density",
    fill = "Reporting Period",
    color = "Reporting Period"
  ) +
  theme_bw() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  ) +
  theme(
    strip.background = element_blank(),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    text = element_text(size = 22)
  )


ggplot(
  df %>%
    filter(
      county == "Orange",
      param == "sigma[hosp]"
    ),
  aes(
    x = value,
  )
) +
  geom_vline(
    data = medians_df %>%
      filter(
        county == "Orange",
        param == "sigma[hosp]"
      ),
    aes(
      xintercept = median_value,
    ),
    linetype = "dashed",
    size = 0.75
  ) +
  geom_density(
    fill = "dodgerblue",
    color = "black",
    alpha = 0.4
  ) +
  facet_grid2(
    #county ~ param,
    period~param,
    scales = "free",
    independent = "x",
    labeller = labeller(param = label_parsed)
  ) +
  labs(
    title = "Overdispersion Only -- Orange County",
    x = "Value",
    y = "Density",
    fill = "Reporting Period",
    color = "Reporting Period"
  ) +
  theme_bw() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  ) +
  theme(
    strip.background = element_blank(),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    text = element_text(size = 22)
  )

