library(patchwork)
library(here)
library(deSolve)
library(tidyverse)
library(scales)
library(pracma)


source(here("src/plotter.R"))


## Import data
sim_curve_1 = read_csv(here("sim-data/curve-1/simulation-seed-1.csv"))
sim_curve_2 = read_csv(here("sim-data/curve-2/simulation-seed-1.csv"))
sim_curve_3 = read_csv(here("sim-data/curve-3/simulation-seed-1.csv"))


## 
plt1 = plotter(sim_data = sim_curve_1)
plt2 = plotter(sim_data = sim_curve_2, show_peaks = FALSE)
plt3 = plotter(sim_data = sim_curve_3, show_peaks = FALSE)


plt1
plt2
plt3


sim_curve_3 %>%
  mutate(h_over_i = H_total / I_total) %>%
  ggplot(aes(time, h_over_i)) + geom_line() +
  labs(y = "H_total / I_total", title = "Prevalence ratio over time") + theme_minimal()
