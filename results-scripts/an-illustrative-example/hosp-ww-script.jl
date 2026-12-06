# Load Packages
using UCIWWEIHR
using DataFrames
using FilePathsBase
using LogExpFunctions
using CSV
include("../helpers/helpers.jl")

# Loading Datasets
hosp_df = CSV.read(
    joinpath(
        pwd(),
        "data",
        "an-illustrative-example",
        "ca-prepped-hosp-data.csv"
    ),
    DataFrame
)
ww_df = CSV.read(
    joinpath(
        pwd(),
        "data",
        "an-illustrative-example",
        "ca-prepped-ww-data.csv"
    ),
    DataFrame
)

# Removing forecast period
hosp_df = hosp_df[hosp_df[!, :period] .!= "Forecast", :] 
ww_df = ww_df[ww_df[!, :period] .!= "Forecast", :]
sort!(hosp_df, :obstimes_hosp)
sort!(ww_df, :obstimes_ww)


# Hardcoded Presets
priors_only = false
n_samples = 2500
n_discard_initial = 500
forecast = true
forecast_horizon = 14
H_init = hosp_df.hospitalized_covid_patients[1]
I_init = H_init / 0.03
E_init = I_init
E_init_sd=0.2; log_E_init_mean=log(E_init)
I_init_sd=0.2; log_I_init_mean=log(I_init)
H_init_sd=0.2; log_H_init_mean=log(H_init)
gamma_sd=0.04; log_gamma_mean=log(1/2)
nu_sd=0.04; log_nu_mean=log(1/6)
epsilon_sd=0.04; log_epsilon_mean=log(1/6)
rho_gene_sd=0.5; log_rho_gene_mean=log(50)
sigma_ww_sd=0.05; log_sigma_ww_mean=log(0.44)   
sigma_hosp_sd=0.1; log_sigma_hosp_mean=log(130.0)  
Rt_init_sd=0.1; Rt_init_mean=log(1.1)
sigma_Rt_sd=0.075; sigma_Rt_mean=log(0.025)
w_init_sd=0.5; w_init_mean=logit(0.03)
sigma_w_sd=0.2; sigma_w_mean=-3.5
message = true
model_params = create_model_params_time_var_hosp_prev(
    E_init_sd, log_E_init_mean,
    I_init_sd, log_I_init_mean,
    H_init_sd, log_H_init_mean,
    gamma_sd, log_gamma_mean,
    nu_sd, log_nu_mean,
    epsilon_sd, log_epsilon_mean,
    rho_gene_sd, log_rho_gene_mean,
    sigma_ww_sd, log_sigma_ww_mean,  
    sigma_hosp_sd, log_sigma_hosp_mean, 
    Rt_init_sd, Rt_init_mean,
    sigma_Rt_sd, sigma_Rt_mean,
    w_init_sd, w_init_mean,
    sigma_w_sd, sigma_w_mean,
    message
)

# File Paths
result_path = joinpath(
    pwd(), 
    "results", 
    "an-illustrative-example",
    "hosp-ww"
)
raw_file_path = joinpath(
    result_path, 
    "raw"
)
if !isdir(raw_file_path)
    mkpath(raw_file_path)
end
forecast_obj_file_path = joinpath(
    result_path, 
    "forecast-object"
)
if !isdir(forecast_obj_file_path)
    mkpath(forecast_obj_file_path)
end

# Presets
data_hosp = hosp_df.hospitalized_covid_patients
data_wastewater = ww_df.log_conc
obstimes_hosp = hosp_df.obstimes_hosp
obstimes_wastewater = ww_df.obstimes_ww
max_obstime = max(obstimes_hosp[end], obstimes_wastewater[end])
param_change_times = 1:7:max_obstime

# Inits and Fitting
init_params = optimize_many_MAP2_wrapper(
    data_hosp,
    data_wastewater,
    obstimes_hosp,
    obstimes_wastewater,
    param_change_times,
    model_params;
    verbose=false
    )
samples = fit(
    data_hosp,
    data_wastewater,
    obstimes_hosp,
    obstimes_wastewater,
    param_change_times,
    model_params;
    priors_only,
    n_samples,
    n_discard_initial=n_discard_initial,
    init_params = init_params
    )
model_output = uciwweihr_gq_pp(
    samples,
    data_hosp,
    data_wastewater,
    obstimes_hosp,
    obstimes_wastewater,
    param_change_times,
    model_params;
    forecast=forecast,
    forecast_days = forecast_horizon
    )

    # Saving Raw
    CSV.write(
        joinpath(raw_file_path, "pp.csv"),
        model_output[1]
    )
    CSV.write(
	joinpath(raw_file_path, "gq.csv"),
	model_output[2]
    )
    CSV.write(
	joinpath(raw_file_path, "samples.csv"),
	model_output[3]
    )

    # Adding to Forecast Object
    prepped_pp_curr = format_for_eval(
        model_output[1], 
        "data_hosp",
        forecast_horizon
    )
    prepped_pp_curr = prepped_pp_curr[:,(end-forecast_horizon + 1):end]

# Saving Forecast Object
CSV.write(
    joinpath(
        forecast_obj_file_path, 
        "forecast-obj.csv"
    ),
    prepped_pp_curr
)
