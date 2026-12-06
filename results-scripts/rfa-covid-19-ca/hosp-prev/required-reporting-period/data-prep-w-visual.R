## Exploring new time period proposed by CDPH w/ required reporting
library(tidyverse)   
library(patchwork)
library(cowplot)
library(here)
library(scales)


## Reading in data
hosp_df = read_csv(
  here(
    "data/rtf-covid-19-ca/master/",
    "hosp-data.csv"
  )
)
ww_df = read_csv(
  here(
    "data/rtf-covid-19-ca/master/",
    "ww-data.csv"
  )
) %>%
  mutate(
    date = as.Date(date)
  )


## Filtering
# Figuring out earliest need date -- 12 wk eval period w/ each week having 60 days of data
last_date = as.Date("2023-09-27")
start_date = last_date - (7*56)
first_eval_date = last_date - (7*12)
first_fit_date = start_date + (7*16)


subset_hosp_df = hosp_df %>%
  filter(
    date >= start_date,
    date <= last_date,
    county %in% c("San Diego", "Orange", "San Francisco")
  ) %>%
  mutate(
    period = case_when(
      date >= first_eval_date & date <= last_date ~ "Eval",
      date >= first_fit_date & date < first_eval_date ~ "Training",
      .default = "Tuning"
    ),
    period = as.factor(period)
  )
subset_ww_df = ww_df %>%
  filter(
    date >= start_date,
    date <= last_date,
    county %in% c("San Diego", "Orange", "San Francisco")
  ) %>%
  mutate(
    period = case_when(
      date >= first_eval_date & date <= last_date ~ "Eval",
      date >= first_fit_date & date < first_eval_date ~ "Training",
      .default = "Tuning"
    ),
    period = as.factor(period)
  )

full_dates = seq(
  start_date,
  last_date,
  by = "day"
)
prepped_hosp_df = subset_hosp_df %>%
  mutate(
    obstimes_hosp = match(
      date, 
      full_dates
    )
  )
prepped_ww_df = subset_ww_df %>%
  mutate(
    obstimes_ww = match(
      date, 
      full_dates
    )
  )

## Plot
label_size = 6
period_rects = tibble(
  period = factor(
    c("Tuning", "Training", "Eval"),
    levels = c("Tuning", "Training", "Eval")
  ),
  xmin = c(start_date, first_fit_date, first_eval_date),
  xmax = c(first_fit_date, first_eval_date, last_date)
)
hosp_plot = ggplot(
  prepped_hosp_df,
  aes(
    x = date,
    y = hospitalized_covid_patients,
    color = county
  )
) +
  geom_rect(
    data = period_rects,
    aes(
      xmin = xmin,
      xmax = xmax,
      fill = period
    ),
    ymin = -Inf,
    ymax = Inf,
    alpha = 0.30,
    inherit.aes = FALSE
  ) +
  geom_label(
    inherit.aes = FALSE,
    x = as.Date("2022-10-15"),
    y = 375,
    label = "Tuning",
    fontface = "bold",
    size = label_size
  ) +
  geom_label(
    inherit.aes = FALSE,
    x = as.Date("2023-05-15"),
    y = 375,
    label = "Training",
    fontface = "bold",
    size = label_size
  ) +
  geom_label(
    inherit.aes = FALSE,
    x = as.Date("2023-08-15"),
    y = 375,
    label = "Eval",
    fontface = "bold",
    size = label_size
  ) +
  geom_vline(
    xintercept = as.numeric(c(last_date, start_date, first_fit_date, first_eval_date)),
    linetype = "dashed",
    linewidth = 0.6,
    color = "grey30"
  ) +
  geom_line(
    size = 0.75
  ) +
  scale_x_date( 
    limits = c(
      as.Date(min(subset_hosp_df$date)), 
      as.Date(max(subset_hosp_df$date))
    ),
    date_breaks = "1 month", 
    date_labels =  "%b %Y",
    minor_breaks = NULL
  ) +
  scale_color_manual(
    breaks = c("Orange", "San Diego", "San Francisco"),
    values = c("goldenrod2", "indianred2", "steelblue2")
  ) +
  scale_fill_manual(
    values = c(
      "Tuning" = "grey85",
      "Training"    = "lightskyblue1",
      "Eval"   = "moccasin"
    ),
    name = "Period"
  ) +
  labs(
    title = "Hospitalization Prevalence for COVID-19 Patients",
    y = "Census Count",
    x = "Date",
    color = "County"
  ) +
  guides(
    fill = "none"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    text = element_text(size = 22)
  )
ww_plot = ggplot(
  prepped_ww_df,
  aes(
    x = date,
    y = log_conc,
    color = county
  )
) +
  geom_rect(
    data = period_rects,
    aes(
      xmin = xmin,
      xmax = xmax,
      fill = period
    ),
    ymin = -Inf,
    ymax = Inf,
    alpha = 0.30,
    inherit.aes = FALSE
  ) +
  geom_vline(
    xintercept = as.numeric(c(last_date, start_date, first_fit_date, first_eval_date)),
    linetype = "dashed",
    linewidth = 0.6,
    color = "grey30"
  ) +
  geom_line(
    size = 0.75
  ) +
  scale_x_date( 
    limits = c(
      as.Date(min(subset_hosp_df$date)), 
      as.Date(max(subset_hosp_df$date))
    ),
    date_breaks = "1 month", 
    date_labels =  "%b %Y",
    minor_breaks = NULL
  ) +
  scale_color_manual(
    breaks = c("Orange", "San Diego", "San Francisco"),
    values = c("goldenrod2", "indianred2", "steelblue2")
  ) +
  scale_fill_manual(
    values = c(
      "Tuning" = "grey85",
      "Training"    = "lightskyblue1",
      "Eval"   = "moccasin"
    ),
    name = "Period"
  ) +
  labs(
    title = "Viral RNA Concentration in Wastewater",
    y = "Log Conc.",
    x = "Date",
    color = "County"
  ) +
  guides(
    fill = "none"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    text = element_text(size = 22)
  )


hosp_plot / ww_plot +
  plot_layout(
    guides = "collect",
    axis_titles = "collect_x",
    axes = "collect_x"
  ) & 
  theme(
    legend.position = "bottom"
  )



# Writing csv
write_csv(
  prepped_hosp_df,
  file = here(
    "data/rtf-covid-19-ca/hosp-prev/required-reporting-period/",
    "prepped-hosp-data.csv"
  )
)
write_csv(
  prepped_ww_df,
  file = here(
    "data/rtf-covid-19-ca/hosp-prev/required-reporting-period/",
    "prepped-ww-data.csv"
  )
)
