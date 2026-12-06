library(tidyverse)
library(here)


arimax_fc = read_csv(
  here(
    "results/rtf-covid-19-ca/hosp-prev/required-reporting-period/arimax-fc-alt.csv"
  )
)


arimax_fc %>%
  select(county, model, order) %>%
  unique()
