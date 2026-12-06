library(here)
library(tidyverse)
library(patchwork)


scored = read_csv(here("results/simulation-study/scored.csv")) %>%
  mutate(
    curve = case_when(
      curve == "curve-1" ~ "Curve 1",
      curve == "curve-2" ~ "Curve 2",
      curve == "curve-3" ~ "Curve 3",
    ),
    model = case_when(
      model == "eihr-h-ww" ~ "EIHR-h-ww",
      .default = model
    ),
    model = factor(
      model,
      levels = c("EIHR-h-ww", "concrt")
    )
  )
custom_theme = theme_bw() + 
  theme(
    #plot.background = element_rect(fill = "whitesmoke"),
    strip.background = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA),
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    strip.text.y = element_blank(),
    legend.text = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    text = element_text(size = 22)
  )

## Envelope
envelope = scored %>%
  ggplot()  +
  geom_hline(
    yintercept = 0.8,
    color = "black",
    linetype = "dashed"
  ) +
  geom_boxplot(
    aes(
      x = model,
      y = envelope,
    ),
    fill = "dodgerblue",
    alpha = 0.2
  ) +
  labs(
    title = "Envelope",
    y = "Envelope",
    x = "Model"
  ) +
  facet_wrap(
    .~curve,
    #scales = "free"
  ) +
  custom_theme +
  theme(
    axis.text.x = element_text(angle = 45, hjust=1),
    #axis.text.x = element_blank(),
    axis.title.x = element_blank()
  )


## deviation
deviation = scored %>%
  ggplot()  +
  geom_hline(
    yintercept = 0,
    color = "black",
    linetype = "dashed"
  ) +
  geom_boxplot(
    aes(
      x = model,
      y = abs_dev,
    ),
    fill = "dodgerblue",
    alpha = 0.2
  ) +
  labs(
    title = "Deviation",
    y = "Deviation",
    x = "Model"
  ) +
  facet_wrap(
    .~curve,
    #scales = "free"
  ) +
  custom_theme +
  theme(
    axis.text.x = element_text(angle = 45, hjust=1),
    #axis.text.x = element_blank(),
    axis.title.x = element_blank()
  )


## MCIW
mciw = scored %>%
  ggplot()  +
  geom_boxplot(
    aes(
      x = model,
      y = mciw,
    ),
    fill = "dodgerblue",
    alpha = 0.2
  ) +
  labs(
    title = "MCIW",
    y = "MCIW",
    x = "Model"
  ) +
  facet_wrap(
    .~curve,
    #scales = "free"
  ) +
  custom_theme +
  theme(
    axis.text.x = element_text(angle = 45, hjust=1),
    #axis.text.x = element_blank(),
    axis.title.x = element_blank()
  )


## mcrps
mcrps = scored %>%
  ggplot()  +
  geom_boxplot(
    aes(
      x = model,
      y = mcrps,
    ),
    fill = "dodgerblue",
    alpha = 0.2
  ) +
  labs(
    title = "MCRPS",
    y = "MCRPS",
    x = "Model"
  ) +
  facet_wrap(
    .~curve,
    #scales = "free"
  ) +
  custom_theme +
  theme(
    axis.text.x = element_text(angle = 45, hjust=1),
    #axis.text.x = element_blank(),
    axis.title.x = element_blank()
  )


## Curve Plots
data_path = here("data/simulation-study/")
curve_files = list.files(
  data_path, 
  pattern = "\\.csv$", 
  recursive = TRUE, 
  full.names = TRUE
) %>%
  keep(str_detect(., "simulation-seed-1.csv")) 
#curve_files = curve_files[!(str_detect(curve_files, "testfile") | str_detect(curve_files, "curve-1"))]
curve_files = curve_files[!(str_detect(curve_files, "testfile"))]
true_rt_df = curve_files %>%
  set_names() %>%
  map_dfr(read_csv, .id = "file") %>%
  mutate(
    curve = str_extract(file, "curve-\\d+"),
    seed  = str_extract(file, "seed-\\d+"),
    seed  = str_remove(seed, "seed-") %>% as.integer()
  ) %>%
  select(curve, seed, rt, time) %>%
  mutate(
    curve = case_when(
      curve == "curve-1" ~ "Curve 1",
      curve == "curve-2" ~ "Curve 2",
      curve == "curve-3" ~ "Curve 3",
    ),
    
  )
rt_plot = true_rt_df %>%
  ggplot() +
  geom_hline(
    yintercept = 1,
    color = "black",
    linetype = "dashed"
  ) +
  geom_line(
    aes(
      x = time,
      y = rt
    )
  ) +
  scale_y_log10(
    breaks = c(0.8, 0.9, 1, 1.1, 1.3, 1.5)
  ) +
  labs(
    title = "Effective Repoduction Number Curves",
    y = "Rt",
    x = "Time"
  ) +
  #coord_cartesian(ylim = c(0.6,1.4)) +
  facet_wrap(
    .~curve,
    scales = "free_x"
  ) +
  custom_theme
rt_plot



## Combined
(rt_plot) / (deviation + mciw + envelope) +
  plot_layout(
    axes = "collect_x",
    axis_titles = "collect_x",
    heights = c(1,2)
  ) & 
  #plot_annotation(
  #  tag_levels = "A"
  #) &
  theme(
    text = element_text(size = 22)
  )


(deviation + mciw + envelope )+
  plot_layout(
    axes = "collect_x",
    axis_titles = "collect_x"
  )

