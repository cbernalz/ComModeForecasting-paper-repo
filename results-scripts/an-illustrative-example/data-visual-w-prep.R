library(tidyverse)
library(here)


## Loading data
# cdc hosp data
ca_hosp_data_raw = read_csv(
  here(
    "data/an-illustrative-example/master",
    "ca-state-level-hosp-data.csv"
  )
)
# cdph ww data
ca_ww_data = read_csv(
  here(
    "data/an-illustrative-example/master",
    "ca-state-level-ww-data.csv"
  )
)

## Removing and prepping colmns
ca_hosp_data = ca_hosp_data_raw %>%
  mutate(
    hospitalized_covid_patients = `Total Patients Hospitalized with COVID-19`,
    date = `Week Ending Date` - 3,
    total_reporting_hosp = `Number Hospitals Reporting Total Patients Hospitalized with COVID-19`
  ) %>%
  select(
    county, date, hospitalized_covid_patients, total_reporting_hosp
  )
ca_hosp_data





## CA ww and hosp (ww - CDPH, hosp - CDC) prep and plot
ca_hosp_subset_data = ca_hosp_data %>%
  filter(
    date >= as.Date("2024-11-01")
  )
ca_ww_subset_data = ca_ww_data %>%
  filter(
    date >= as.Date("2024-11-01")
  )

max(ca_hosp_subset_data$date)
max(ca_ww_subset_data$date)

ca_hosp_subset_data = ca_hosp_subset_data %>%
  mutate(
    period = case_when(
      date <= as.Date("2025-02-26") ~ "Fit",
      .default = "Forecast"
    )
  )
ca_ww_subset_data = ca_ww_subset_data %>%
  mutate(
    period = case_when(
      date <= as.Date("2025-02-26") ~ "Fit",
      .default = "Forecast"
    )
  )

ca_hosp_plot = ggplot(
  ca_hosp_subset_data,
  aes(
    x = date,
    y = hospitalized_covid_patients,
    shape = period,
    color = period
  )
) +
  geom_line(linetype = "dashed") +
  geom_point(
    size = 2.5
  ) +
  scale_x_date( 
    date_breaks = "1 month", 
    date_labels =  "%b %Y"
  ) +
  scale_color_manual(
    breaks = c("Fit", "Forecast"),
    values = c("black", "red")
  ) +
  scale_shape_manual(
    breaks = c("Fit", "Forecast"),
    values = c(16, 1)
  ) +
  labs(
    title = "Hospitalizations Caused by Pathogen in Wastewater for California",
    y = "Hospitalizations",
    x = "Date",
    shape = "Period",
    color = "Period"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust=1),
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
ca_ww_plot = ggplot(
  ca_ww_subset_data,
  aes(
    x = as.Date(date),
    y = log_conc,
    shape = period,
    color = period
  )
) +
  geom_line(linetype = "dashed") +
  geom_point(
    size = 2.5
  ) +
  scale_x_date( 
    date_breaks = "1 month", 
    date_labels =  "%b %Y"
  ) +
  scale_color_manual(
    breaks = c("Fit", "Forecast"),
    values = c("black", "red")
  ) +
  scale_shape_manual(
    breaks = c("Fit", "Forecast"),
    values = c(16, 1)
  ) +
  labs(
    title = "Log Concentration of Pathogen Genome in Wastewater for California",
    y = "Log Conc.",
    x = "Date",
    shape = "Period",
    color = "Period"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust=1),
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

ca_total_plot = ca_hosp_plot / ca_ww_plot +
  plot_layout(
    guides = "collect",
    axis_titles = "collect"
  ) &
  theme(
    legend.position = "bottom"
  )

ca_total_plot
 
 
 
 
 
## Prepping data
min_date = min(
  min(ca_hosp_subset_data$date),
  as.Date(min(ca_ww_subset_data$date))
)
max_date = max(
  max(ca_hosp_subset_data$date),
  as.Date(max(ca_ww_subset_data$date))
)
max_date

ca_hosp_prepped_data = ca_hosp_subset_data %>%
  mutate(
    obstimes_hosp = match(
      as.Date(date), 
      seq(
        min_date,
        max_date,
        by = "day"
      )
    )
  )
ca_ww_prepped_data = ca_ww_subset_data %>%
  mutate(
    obstimes_ww = match(
      as.Date(date), 
      seq(
        min_date,
        max_date,
        by = "day"
      )
    )
  )


## Writing Data
# write_csv(
#   ca_hosp_prepped_data,
#   here(
#     "data/state-level",
#     "ca-prepped-hosp-data.csv"
#   )
# )
# write_csv(
#   ca_ww_prepped_data,
#   here(
#     "data/state-level",
#     "ca-prepped-ww-data.csv"
#   )
# )







  