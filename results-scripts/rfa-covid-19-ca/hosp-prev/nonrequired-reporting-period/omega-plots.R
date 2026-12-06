library(tidyverse)
library(here)
library(patchwork)


gq_hosp_ww = rbind(
  read_csv(
    here(
      "results/rtf-covid-19-ca/raw-exp/week-ahead-analysis/orange/hosp-ww/raw/forecast-date-2024-07-24/gq.csv"
    )
  ) %>%
    mutate(county = "Orange") %>%
    select(matches("w_t"), iteration, county),
  read_csv(
    here(
      "results/rtf-covid-19-ca/raw-exp/week-ahead-analysis/san-diego/hosp-ww/raw/forecast-date-2024-07-24/gq.csv"
    )
  ) %>% 
    mutate(county = "San Diego") %>%
    select(matches("w_t"), iteration, county),
  read_csv(
    here(
      "results/rtf-covid-19-ca/raw-exp/week-ahead-analysis/san-francisco/hosp-ww/raw/forecast-date-2024-07-24/gq.csv"
    )
  ) %>%
    mutate(county = "San Francisco") %>%
    select(matches("w_t"), iteration, county)
)


prepped_gq = gq_hosp_ww %>% 
  pivot_longer(
    cols = -c(iteration, county)
  ) %>%
  mutate(
    n_week = str_extract(
      name, 
      "(?<=\\[)\\d+(?=\\])"
    ),
    n_week = as.numeric(n_week)
  ) %>% 
  group_by(iteration, county) %>%
  slice(rep(row_number(), 7)) %>%
  arrange(n_week) %>%
  group_by(iteration, county) %>%
  mutate(n_day = row_number()) %>%
  arrange(n_day) %>%
  group_by(county, n_day) %>%
  summarize(
    lower_50th = quantile(value, 0.25),
    lower_80th = quantile(value, 0.1),
    lower_95th = quantile(value, 0.025),
    upper_50th = quantile(value, 0.75),
    upper_80th = quantile(value, 0.9),
    upper_95th = quantile(value, 0.975),
    median = median(value),
    n_week = unique(n_week)
  )

write_csv(
  prepped_gq,
  file = here("prepped_gq_omega.csv")
)

ggplot(prepped_gq) +
  geom_line(
    aes(
      x = n_day,
      y = median
    ),
    color = "dodgerblue"
  ) +
  geom_ribbon(
    aes(
      x = n_day,
      ymin = lower_95th,
      ymax = upper_95th,
      #fill = bayes
    ),
    fill = "dodgerblue",
    alpha = 0.1
  ) +
  geom_ribbon(
    aes(
      x = n_day,
      ymin = lower_80th,
      ymax = upper_80th,
      #fill = bayes
    ),
    fill = "dodgerblue",
    alpha = 0.2
  ) +
  geom_ribbon(
    aes(
      x = n_day,
      ymin = lower_50th,
      ymax = upper_50th,
      #fill = bayes
    ),
    fill = "dodgerblue",
    alpha = 0.3
  ) + 
  facet_wrap(county ~.)
