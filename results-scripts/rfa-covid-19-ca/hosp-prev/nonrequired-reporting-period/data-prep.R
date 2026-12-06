## Prepares the data for week ahead analysis.
library(tidyverse)
library(patchwork)
library(here)

## Prepping master
ww_df = read.csv(
  here(
    "data/rfa-covid-19-ca/master/ww-data.csv"
  )
)
hosp_df = read.csv(
  here(
    "data/rfa-covid-19-ca/master/hosp-data.csv"
  )
)
ww_df = ww_df %>%
  select(
    county, date, log_conc
  ) %>%
  filter(
    date >= "2023-07-03",
    date <= "2024-07-31"
  ) %>%
  mutate(
    date = as.Date(date),
    period = case_when(
      date <= "2023-10-29" ~ "Tuning",
      date > "2023-10-29" & date <= "2024-05-11" ~ "Fit",
      date > "2024-05-11" ~ "Eval"
    ),
    obstimes_ww = match(
      as.Date(date), 
      seq(
        min(as.Date(date)),
        max(as.Date(date)),
        by = "day"
      )
    )
  ) %>%
  group_by(date, county, obstimes_ww) %>%
  mutate(
    log_conc = sum(log_conc, na.rm = TRUE)
  ) %>%
  ungroup()
hosp_df = hosp_df %>%
  filter(
    date >= "2023-07-03",
    date <= "2024-07-31"
  ) %>%
  mutate(
    date = as.Date(date),
    period = case_when(
      date <= "2023-10-29" ~ "Tuning",
      date > "2023-10-29" & date <= "2024-05-11" ~ "Fit",
      date > "2024-05-11" ~ "Eval"
    ),
    obstimes_hosp = match(
      date, 
      seq(
        min(as.Date(date)),
        max(as.Date(date)),
        by = "day"
      )
    )
  ) %>%
  group_by(date, county, obstimes_hosp) %>%
  mutate(
    hospitalized_covid_patients = sum(hospitalized_covid_patients, na.rm = TRUE)
  ) %>%
  unique() %>%
  ungroup()


counties_of_int = c(
  "Orange", "San Francisco", "San Diego"
)
hosp_df = hosp_df %>%
  filter(county %in% counties_of_int)
ww_df = ww_df %>%
  filter(county %in% counties_of_int)


# Writing csv
write_csv(
  hosp_df,
  file = here(
    "data/rfa-covid-19-ca/hospitalization-prevelence/nonrequired-reporting-period",
    "prepped-hosp-data.csv"
  )
)
write_csv(
  ww_df,
  file = here(
    "data/rfa-covid-19-ca/hospitalization-prevelence/nonrequired-reporting-period",
    "prepped-ww-data.csv"
  )
)

