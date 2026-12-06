library(patchwork)
library(tidyverse)
library(scales)
library(pracma)

plotter = function(sim_data, show_peaks = TRUE) {
  
  create_peak_df <- function(data, variable, minpeakdistance = NULL) {
    if (!is.null(minpeakdistance)) {
      peaks <- findpeaks(data[[variable]], minpeakdistance = minpeakdistance)
    } else {
      peaks <- findpeaks(data[[variable]])
    }
    if (is.null(peaks)) return(NULL)
    tibble(
      value = peaks[, 1],
      index = peaks[, 2]
    ) %>% mutate(time = data$time[index])
  }
  
  add_peak_layers <- function(plot, data, label = NULL) {
    if (is.null(data)) return(plot)
    plot +
      geom_point(
        data = data,
        aes(x = time, y = value),
        color = "red",
        size = 2
      ) +
      geom_text(
        data = data,
        aes(x = time, y = value, label = time),
        vjust = -1,
        color = "blue",
        size = 3
      )
  }
  
  # rt_plot
  rt_peaks <- if (show_peaks) create_peak_df(sim_data, "rt") else NULL
  rt_plot <- sim_data %>%
    ggplot() +
    geom_hline(yintercept = 1, linetype = "dashed") +
    geom_line(aes(x = time, y = rt)) +
    scale_y_log10() +
    coord_cartesian(clip = "off") +
    labs(y = "rt") +
    theme_bw()
  rt_plot <- add_peak_layers(rt_plot, rt_peaks)
  
  # s_plot (no peaks)
  s_plot <- sim_data %>%
    ggplot(aes(x = time, y = S)) +
    geom_line() +
    scale_y_continuous(labels = label_number()) +
    coord_cartesian(clip = "off") +
    labs(y = "True S") +
    theme_bw()
  
  # e_plot
  e_peaks <- if (show_peaks) create_peak_df(sim_data, "E") else NULL
  e_plot <- sim_data %>%
    ggplot(aes(x = time, y = E)) +
    geom_line() +
    scale_y_continuous(labels = label_number()) +
    coord_cartesian(clip = "off") +
    labs(y = "True E") +
    theme_bw()
  e_plot <- add_peak_layers(e_plot, e_peaks)
  
  # i_plot
  i_peaks <- if (show_peaks) create_peak_df(sim_data, "I_total") else NULL
  i_plot <- sim_data %>%
    ggplot(aes(x = time, y = I_total)) +
    geom_line() +
    scale_y_continuous(labels = label_number()) +
    coord_cartesian(clip = "off") +
    labs(y = "True I") +
    theme_bw()
  i_plot <- add_peak_layers(i_plot, i_peaks)
  
  # h_plot
  h_peaks <- if (show_peaks) create_peak_df(sim_data, "H_total") else NULL
  h_plot <- sim_data %>%
    ggplot(aes(x = time, y = H_total)) +
    geom_line() +
    scale_y_continuous(labels = label_number()) +
    coord_cartesian(clip = "off") +
    labs(y = "True H") +
    theme_bw()
  h_plot <- add_peak_layers(h_plot, h_peaks)
  
  # ww_plot
  ww_peaks <- if (show_peaks) create_peak_df(sim_data, "obs_log_mean_copiesten", minpeakdistance = 150) else NULL
  ww_plot <- sim_data %>%
    ggplot(aes(x = time, y = obs_log_mean_copiesten)) +
    geom_line() +
    scale_y_continuous(labels = label_number()) +
    coord_cartesian(clip = "off") +
    labs(y = "Obs Log Conc.") +
    theme_bw()
  ww_plot <- add_peak_layers(ww_plot, ww_peaks)
  
  # hosp_plot
  hosp_peaks <- if (show_peaks) create_peak_df(sim_data, "obs_hosp_count", minpeakdistance = 150) else NULL
  hosp_plot <- sim_data %>%
    ggplot(aes(x = time, y = obs_hosp_count)) +
    geom_line() +
    scale_y_continuous(labels = label_number()) +
    coord_cartesian(clip = "off") +
    labs(y = "Obs Hosp. Count") +
    theme_bw()
  hosp_plot <- add_peak_layers(hosp_plot, hosp_peaks)
  
  # Final plot
  plt <- ((rt_plot / s_plot / e_plot / i_plot / h_plot) | (ww_plot / hosp_plot)) +
    plot_layout(
      axes = "collect_x",
      axis_titles = "collect_x",
      ncol = 2
    )
  
  return(plt)
}
