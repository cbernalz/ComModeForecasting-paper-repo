## Hospitalization Prevelence -- Period with mandatory reporting

1. Run `data-prep-w-visual.R` to ensure format and periods are assigned.
2. Baseline timeseries models were fit using this repo 
https://github.com/thanasibakis/baseline-hosp-models, but results for it are in 
the results folder already.
3. ARIMAX forecasts are generated in the `arimax-forecast.R` and an order table 
can be seen in `arimax-order-table.R`.  Prior to running, ensure that the 
`interp-ww-daily.R` script has been run to ensure daily wastewater 
concentrations.
4. Run tuning-period-script.R to generate priors for sigma_hosp and sigma_ww.
5. Run julia, ".jl", scripts.
6. Run `creating-forecast-obj.R` to put all forecasts into required formats.
7. `result-plot.R` generates plots placed in the paper.