## Envelope
## Mean credible interval width
## Absolute deviation
## CRPS
library(here)
library(tidyverse)
library(scoringutils)


## Reading in true Rt data
data_path = here("data/simulation-study/")
curve_files = list.files(
  data_path, 
  pattern = "\\.csv$", 
  recursive = TRUE, 
  full.names = TRUE
) %>%
  #discard(str_detect(., "curve-1")) %>%      # temporary line!!!
  discard(str_detect(., "testfile"))
true_rt_df = curve_files %>%
  set_names() %>%
  map_dfr(read_csv, .id = "file") %>%
  mutate(
    curve = str_extract(file, "curve-\\d+"),
    seed  = str_extract(file, "seed-\\d+"),
    seed  = str_remove(seed, "seed-") %>% as.integer()
  ) %>%
  select(curve, seed, rt, time)


## Scoring - eihr-h-ww
result_path = here("results/simulation-study/eihr-h-ww")
result_files = list.files(
  result_path,
  pattern = "gq\\.csv$",
  recursive = TRUE,
  full.names = TRUE
) %>%
  str_subset("/raw/") %>%
  str_subset("simulation-seed-\\d+") %>%
  #discard(str_detect(., "curve-1")) %>%     # temporary line!!!
  discard(str_detect(., "testfile"))
eihr_h_ww_gqs = result_files %>%
  set_names() %>%
  map_dfr(read_csv, .id = "file") %>%
  mutate(
    model = "eihr-h-ww",
    curve = str_extract(file, "curve-\\d+"),
    seed  = str_extract(file, "simulation-seed-\\d+") %>%
      str_remove("simulation-seed-") %>%
      as.integer()
  ) %>%
  select(
    model, curve, seed, iteration, matches("rt_vals")
  ) 
prepped_eihr_h_ww_gqs = eihr_h_ww_gqs %>%
  group_by(
    model, curve, seed, iteration
  ) %>%
  pivot_longer(
    -c(model, curve, seed, iteration)
  ) %>%
  mutate(
    time = str_extract(name, "(?<=\\[)\\d+(?=\\])") %>% as.numeric()
  ) %>%
  slice(rep(row_number(), 7)) %>%
  arrange(model, curve, seed, iteration, time) %>%
  group_by(
    model, curve, seed, iteration
  ) %>%
  mutate(
    time = row_number(),
    #name = "Rt"
  ) %>%
  ungroup() %>%
  filter(
    time <= 100
  )
summary_eihr_h_ww_gqs = prepped_eihr_h_ww_gqs %>%
  group_by(model, curve, seed, time) %>%
  summarize(
    lower_80 = quantile(value, 0.1),
    upper_80 = quantile(value, 0.9),
    median   = median(value),
    .groups = "drop"
  )
eihr_h_ww_scored = summary_eihr_h_ww_gqs %>%
  left_join(
    true_rt_df, 
    by = c("curve", "seed", "time")
  ) %>%
  group_by(model, curve, seed) %>%
  summarize(
    envelope = mean(rt >= lower_80 & rt <= upper_80, na.rm = TRUE),
    mciw = mean(upper_80 - lower_80, na.rm = TRUE),
    abs_dev = mean(abs(median - rt), na.rm = TRUE),
    .groups = "drop"
  )
eihr_h_ww_crps = prepped_eihr_h_ww_gqs %>%
  left_join(
    true_rt_df, 
    by = c("curve", "seed", "time")
  ) %>%
  mutate(
    predicted = value,
    sample_id = iteration,
    observed = rt
  ) %>%
  select(
    model, curve, seed, time, predicted, observed, sample_id
  ) %>%
  as_forecast_sample(
    forecast_unit = c(
      "model", "curve", "seed", "time"
    )
  ) %>%
  score() %>%
  select(
    model, curve, seed, time, crps
  ) %>%
  group_by(model, curve, seed) %>%
  summarise(
    mcrps = mean(crps),
    .groups = "drop"
  )
eihr_h_ww_scored = eihr_h_ww_scored %>% 
  left_join(
    eihr_h_ww_crps,
    by = c("model", "curve", "seed")
  )


## Scoring - concrt
result_path = here("results/simulation-study/concrt")
result_files = list.files(
  result_path,
  pattern = "gq\\.csv$",
  recursive = TRUE,
  full.names = TRUE
) %>%
  str_subset("/raw/") %>%
  str_subset("simulation-seed-\\d+") %>%
  #discard(str_detect(., "curve-1")) %>%     # temporary line!!!
  discard(str_detect(., "testfile"))
concrt_gqs = result_files %>%
  set_names() %>%
  map_dfr(read_csv, .id = "file") %>%
  mutate(
    model = "concrt",
    curve = str_extract(file, "curve-\\d+"),
    seed  = str_extract(file, "simulation-seed-\\d+") %>%
      str_remove("simulation-seed-") %>%
      as.integer()
  ) %>%
  select(
    model, curve, seed, iteration, matches("rt_t_values")
  ) %>%
  select(
    -`rt_t_values[1]`      # removing rt_init, time 0
  )
prepped_concrt_gqs = concrt_gqs %>%
  group_by(
    model, curve, seed, iteration
  ) %>%
  pivot_longer(
    -c(model, curve, seed, iteration)
  ) %>%
  mutate(
    time = str_extract(name, "(?<=\\[)\\d+(?=\\])") %>% as.numeric() - 1
  ) %>%
  slice(rep(row_number(), 7)) %>%
  arrange(model, curve, seed, iteration, time) %>%
  group_by(
    model, curve, seed, iteration
  ) %>%
  mutate(
    time = row_number(),
    #name = "Rt"
  ) %>%
  ungroup() %>%
  filter(
    time <= 100
  )
summary_concrt_gqs = prepped_concrt_gqs %>%
  group_by(model, curve, seed, time) %>%
  summarize(
    lower_80 = quantile(value, 0.1),
    upper_80 = quantile(value, 0.9),
    median   = median(value),
    .groups = "drop"
  )
concrt_scored = summary_concrt_gqs %>%
  left_join(
    true_rt_df, 
    by = c("curve", "seed", "time")
  ) %>%
  group_by(model, curve, seed) %>%
  summarize(
    envelope = mean(rt >= lower_80 & rt <= upper_80, na.rm = TRUE),
    mciw = mean(upper_80 - lower_80, na.rm = TRUE),
    abs_dev = mean(abs(median - rt), na.rm = TRUE),
    .groups = "drop"
  )
concrt_crps = prepped_concrt_gqs %>%
  left_join(
    true_rt_df, 
    by = c("curve", "seed", "time")
  ) %>%
  mutate(
    predicted = value,
    sample_id = iteration,
    observed = rt
  ) %>%
  select(
    model, curve, seed, time, predicted, observed, sample_id
  ) %>%
  as_forecast_sample(
    forecast_unit = c(
      "model", "curve", "seed", "time"
    )
  ) %>%
  score() %>%
  select(
    model, curve, seed, time, crps
  ) %>%
  group_by(model, curve, seed) %>%
  summarise(
    mcrps = mean(crps),
    .groups = "drop"
  )
concrt_scored = concrt_scored %>% 
  left_join(
    concrt_crps,
    by = c("model", "curve", "seed")
  )


## Combining and saving
scored = rbind(
  eihr_h_ww_scored,
  concrt_scored
)
write_csv(
  scored,
  file = here("results/simulation-study/scored.csv")
)
