# Load Packages
using UCIWWEIHR
using DataFrames
using FilePathsBase
using LogExpFunctions
using CSV
using Dates
include(
    joinpath(
        pwd(),
        "results-scripts",
        "helpers",
        "helpers.jl"
    )
)

# Loading Datasets
hosp_df = CSV.read(
    joinpath(
        pwd(),
        "data",
        "retrospective-forecasting-of-covid-19-hospitalizations-in-california-state",
        "required-reporting-period",
        "prepped-hosp-data.csv"
    ),
    DataFrame
)
ww_df = CSV.read(
    joinpath(
        pwd(),
        "data",
        "retrospective-forecasting-of-covid-19-hospitalizations-in-california-state",
        "required-reporting-period",
        "prepped-ww-data.csv"
    ),
    DataFrame
)
tuning_spline_df = CSV.read(
    joinpath(
        pwd(),
        "data",
        "retrospective-forecasting-of-covid-19-hospitalizations-in-california-state",
        "required-reporting-period",
        "tuning-spline-results.csv"
    ),
    DataFrame
)


# Subsetting County, removing calibration period, and correcting obstimes
county = "Orange"
hosp_df = hosp_df[hosp_df[!, :county] .== county, :]
hosp_df = hosp_df[hosp_df[!, :period] .!= "Tuning", :] 
hosp_df[!, :obstimes_hosp] = hosp_df[!, :obstimes_hosp] .- minimum(hosp_df[!, :obstimes_hosp]) .+ 1
ww_df = ww_df[ww_df[!, :county] .== county, :]
ww_df = ww_df[ww_df[!, :period] .!= "Tuning", :]
ww_df[!, :obstimes_ww] = ww_df[!, :obstimes_ww] .- minimum(ww_df[!, :obstimes_ww]) .+ 1
sort!(hosp_df, :obstimes_hosp)
sort!(ww_df, :obstimes_ww)

start_date = Date("2023-06-21")
end_date = Date("2023-09-20")
date_sequence = start_date:Week(1):end_date
forecast_obj = DataFrame(
    forecast_dates = date_sequence
)
for i in 1:14
    colname = Symbol("forecast+$i")
    forecast_obj[!, colname] = [Vector{Any}() for _ in 1:length(date_sequence)]
end

# Hardcoded Presets
priors_only = false
n_samples = 2000
n_discard_initial = 500
forecast_horizon = 14
forecast = true
sigma_hosp_mean_spline = tuning_spline_df[tuning_spline_df[!,:county] .== county .&& tuning_spline_df[!,:posterior_df] .== "log_hosp_posterior_df", :mean][1] 
sigma_hosp_sd_spline = tuning_spline_df[tuning_spline_df[!,:county] .== county .&& tuning_spline_df[!,:posterior_df] .== "log_hosp_posterior_df", :sd][1]
sigma_ww_mean_spline = tuning_spline_df[tuning_spline_df[!,:county] .== county .&& tuning_spline_df[!,:posterior_df] .== "log_ww_posterior_df", :mean][1] 
sigma_ww_sd_spline = tuning_spline_df[tuning_spline_df[!,:county] .== county .&& tuning_spline_df[!,:posterior_df] .== "log_ww_posterior_df", :sd][1]

H_init = hosp_df.hospitalized_covid_patients[1]
I_init = H_init / 0.03
E_init = I_init
E_init_sd=0.2; log_E_init_mean=log(E_init)
I_init_sd=0.2; log_I_init_mean=log(I_init)
H_init_sd=0.2; log_H_init_mean=log(H_init)
CH_init = 5.0
gamma_sd=0.04; log_gamma_mean=log(1/2)
nu_sd=0.04; log_nu_mean=log(1/6)
epsilon_sd=0.04; log_epsilon_mean=log(1/6)
rho_gene_sd=0.5; log_rho_gene_mean=log(50)
sigma_ww_sd=sigma_ww_sd_spline; log_sigma_ww_mean=sigma_ww_mean_spline
sigma_hosp_sd=sigma_hosp_sd_spline; log_sigma_hosp_mean=sigma_hosp_mean_spline
Rt_init_sd=0.1; Rt_init_mean=log(1.1);
sigma_Rt_sd=0.075; sigma_Rt_mean=log(0.025);
w_init_sd=0.5; w_init_mean=logit(0.03);
sigma_w_sd=0.2; sigma_w_mean=-3.5;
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
    message;
)


# File Paths
result_path = joinpath(
    pwd(), 
    "results", 
    "retrospective-forecasting-of-covid-19-hospitalizations-in-california-state",
    "required-reporting-period",
    replace(lowercase(county), " " => "-"),
    "hosp-ww"
    #"test"
)
raw_file_path = joinpath(
    result_path, 
    "raw"
    #"raw-priors"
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




# Paralellizing
Threads.@threads for date_index in 1:nrow(forecast_obj)
#for date_index in 1:1
       # Preparing Data Set
        last_obs_date = forecast_obj.forecast_dates[date_index]

        hosp_df_subset = filter(row -> row.date <= last_obs_date, hosp_df)
        ww_df_subset = filter(row -> row.date <= last_obs_date, ww_df)
    
        # Presets
        data_hosp = hosp_df_subset.hospitalized_covid_patients
        data_wastewater = ww_df_subset.log_conc
        obstimes_hosp = hosp_df_subset.obstimes_hosp
        obstimes_wastewater = ww_df_subset.obstimes_ww
        max_obstime = max(length(obstimes_hosp), length(obstimes_wastewater))
        param_change_times = 1:7:max_obstime
    
        # Inits and Fitting
        init_params = optimize_many_MAP2_wrapper(
            data_hosp,
            data_wastewater,
            obstimes_hosp,
            obstimes_wastewater,
            param_change_times,
            model_params;
            verbose=false,
            warning_bool=false,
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
            n_discard_initial = n_discard_initial,
            n_chains = 1,
            init_params = init_params
        )
        model_output = generate_pq_pp(
            samples,
            data_hosp,
            data_wastewater,
            obstimes_hosp,
            obstimes_wastewater,
            param_change_times,
            model_params;
            forecast=forecast, forecast_days=forecast_horizon
        )
        # Saving Raw
        raw_res_folder_name = joinpath(
            raw_file_path,
            "forecast-date-" * string(last_obs_date)
        )
        if !isdir(raw_res_folder_name)
            mkdir(raw_res_folder_name)
        end
        CSV.write(
            joinpath(raw_res_folder_name, "pp.csv"),
            model_output[1]
        )
        CSV.write(
        joinpath(raw_res_folder_name, "gq.csv"),
        model_output[2]
        )
        CSV.write(
        joinpath(raw_res_folder_name, "samples.csv"),
        model_output[3]
        )
    
        # Adding to Forecast Object
        prepped_pp_curr = format_for_eval(
            model_output[1], 
            "data_hosp",
            forecast_horizon
        )
        prepped_pp_curr = prepped_pp_curr[:,end-13:end]
        for i in 1:14
            forecast_obj[date_index,Symbol("forecast+$i")] = prepped_pp_curr[:,i]
        end
        
    end
    
    # Saving Forecast Object
    CSV.write(
        joinpath(
            forecast_obj_file_path, 
            "forecast-obj.csv"
        ),
        forecast_obj
    )
    
