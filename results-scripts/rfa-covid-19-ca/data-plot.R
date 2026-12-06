## Prepares the data for week ahead analysis.
library(tidyverse)
library(patchwork)
library(cowplot)
library(here)
library(scales)

## Reading in data
county_hosp_df = read_csv(
  here(
    "data/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
    "prepped-hosp-data.csv"
  )
)%>%
  mutate(
    period = case_when(
      period == "Fit" ~ "Training",
      .default = period
    )
  )

county_ww_df = read_csv(
  here(
    "data/rtf-covid-19-ca/hosp-prev/nonrequired-reporting-period/",
    "prepped-ww-data.csv"
  )
)%>%
  mutate(
    period = case_when(
      period == "Fit" ~ "Training",
      .default = period
    )
  )

linewidth = 0.75
label_size = 5

## Period rects (shaded regions)
period_rects = tibble(
  period = factor(
    c("Tuning", "Training", "Eval"),
    levels = c("Tuning", "Training", "Eval")
  ),
  xmin = c(
    as.Date(min(county_hosp_df$date)),
    as.Date("2023-10-29"),
    as.Date("2024-05-11")
  ),
  xmax = c(
    as.Date("2023-10-29"),
    as.Date("2024-05-11"),
    as.Date(max(county_hosp_df$date))
  )
)

## County Plot
# hosp plot
county_hosp_plot = ggplot(county_hosp_df) +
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
    xintercept = as.numeric(as.Date("2023-10-29")),
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = as.numeric(as.Date("2024-05-11")),
    linetype = "dashed"
  ) +
  geom_label(
    x = as.Date("2023-07-30"),
    y = 250,
    label = "Tuning",
    fontface = "bold",
    size = label_size
  ) +
  geom_label(
    x = as.Date("2024-03-15"),
    y = 250,
    label = "Training",
    fontface = "bold",
    size = label_size
  ) +
  geom_label(
    x = as.Date("2024-06-15"),
    y = 250,
    label = "Eval",
    fontface = "bold",
    size = label_size
  ) +
  geom_line(
    aes(
      x = date,
      y = hospitalized_covid_patients,
      color = county
    ),
    size = linewidth
  ) +
  scale_y_continuous(labels = label_number()) +
  scale_color_manual(
    breaks = c("Orange", "San Diego", "San Francisco", "California"),
    values = c("goldenrod2", "indianred2", "steelblue2", "mediumpurple2")
  ) +
  scale_fill_manual(
    values = c(
      "Tuning"   = "grey85",
      "Training" = "lightskyblue1",
      "Eval"     = "moccasin"
    ),
    name = "Period"
  ) +
  scale_linetype_manual(
    breaks = c("Tuning", "Training", "Eval"),
    values = c(4, 6, 1)
  ) +
  scale_x_date( 
    limits = c(
      as.Date(min(county_hosp_df$date)) - 1, 
      as.Date(max(county_hosp_df$date)) + 1
    ),
    date_breaks = "1 month", 
    date_labels =  "%b %Y",
    minor_breaks = NULL
  ) +
  #facet_grid(county~., scales = "free_y") +
  labs(
    title = "Hospitalization Prevalence for COVID-19 Patients",
    y = "Hospital Beds",
    x = "Date",
    #shape = "Period",
    color = "County"
    #linetype = "Period"
  ) +
  guides(
    fill = "none"
  ) +
  theme_bw()+
  theme(
    axis.text.x = element_blank()
  )
  # theme(
  #   axis.text.x = element_blank(),# element_text(angle = 45, hjust=1),
  #   axis.title.x = element_blank(),
  #   axis.ticks.x = element_blank(),
  #   plot.background = element_rect(fill = "whitesmoke"),
  #   strip.background = element_blank(),
  #   panel.border = element_rect(colour = "black", fill = NA),
  #   plot.title = element_text(face = "bold", size = 18),
  #   plot.subtitle = element_text(face = "bold"),
  #   axis.title = element_text(face = "bold"),
  #   axis.text = element_text(face = "bold"),
  #   strip.text = element_text(face = "bold"),
  #   legend.text = element_text(face = "bold"),
  #   legend.title = element_text(face = "bold"),
  #   text = element_text(size = 18)
  # )

# ww
county_ww_plot = ggplot(county_ww_df) +
  # geom_rect(
  #   data = period_rects,
  #   aes(
  #     xmin = xmin,
  #     xmax = xmax,
  #     fill = period
  #   ),
  #   ymin = -Inf,
  #   ymax = Inf,
  #   alpha = 0.30,
  #   inherit.aes = FALSE
  # ) +
  # geom_vline(
  #   xintercept = as.numeric(as.Date("2023-10-29")),
  #   linetype = "dashed"
  # ) +
  # geom_vline(
  #   xintercept = as.numeric(as.Date("2024-05-11")),
  #   linetype = "dashed"
  # ) +
  geom_line(
    aes(
      x = date,
      y = log_conc,
      color = county
      #linetype = period
    ),
    size = linewidth
  ) +
  geom_point(
    aes(
      x = date,
      y = log_conc,
      color = county
      #linetype = period
    )) +
  scale_color_manual(
    breaks = c("Orange", "San Diego", "San Francisco", "California"),
    values = c("goldenrod2", "indianred2", "steelblue2", "mediumpurple2")
  ) +
  scale_linetype_manual(
    breaks = c("Tuning", "Training", "Eval"),
    values = c(4, 6, 1)
  ) +
  scale_x_date( 
    limits = c(
      as.Date(min(county_hosp_df$date)) - 1, 
      as.Date(max(county_hosp_df$date)) + 1
    ),
    date_breaks = "1 month", 
    date_labels =  "%b %Y",
    minor_breaks = NULL
  ) +
  scale_fill_manual(
    values = c(
      "Tuning"   = "grey85",
      "Training" = "lightskyblue1",
      "Eval"     = "moccasin"
    ),
    name = "Period"
  ) +
  #facet_grid(county~., scales = "free_y") +
  labs(
    title = "Pathogen Genome Conc. in Wastewater for Orange County, CA, USA",
    y = "Log Conc.",
    x = "Date",
    #shape = "Period",
    color = "County"
    #linetype = "Period"
  ) +
  guides(
    fill = "none"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
# theme(
#   axis.text.x = element_text(angle = 45, hjust=1),
#   plot.background = element_rect(fill = "whitesmoke"),
#   strip.background = element_blank(),
#   panel.border = element_rect(colour = "black", fill = NA),
#   plot.title = element_text(face = "bold", size = 18),
#   plot.subtitle = element_text(face = "bold"),
#   axis.title = element_text(face = "bold"),
#   axis.text = element_text(face = "bold"),
#   strip.text = element_text(face = "bold"),
#   legend.text = element_text(face = "bold"),
#   legend.title = element_text(face = "bold"),
#   text = element_text(size = 18)
# )

## Comb plots

county_hosp_plot / county_ww_plot +
  plot_layout(
    guides = "collect"
  ) &
  theme(
    legend.position = "bottom",
    text = element_text(size = 18)
  )
