# Load Packages
using UCIWWEIHR
using concRt
using DataFrames
using FilePathsBase
using LogExpFunctions
using CSV
# Datasets Path
sim_data_path = joinpath(
    pwd(),
    "data",
    "simulation-study",
    "curve-3"                   ## Change to curve-1, curve-2, curve-3 as needed
)


# Hardcoded Presets
priors_only = true
n_samples = 1500
n_discard_initial = 1500
forecast = false
forecast_horizon = 0

gamma_sd=0.04; log_gamma_mean=log(1/8)
nu_sd=0.04; log_nu_mean=log(1/7)
epsilon_sd=0.04; log_epsilon_mean=log(1/10)

rho_gene_sd=0.5; log_rho_gene_mean=log(0.250)     
sigma_ww_sd=0.25; log_sigma_ww_mean=log(1)

sigma_hosp_sd=0.1; log_sigma_hosp_mean=log(500.0)

Rt_init_sd=0.2; Rt_init_mean=log(1)
sigma_Rt_sd=0.1; sigma_Rt_mean=log(0.175)
w_init_sd=0.5; w_init_mean=logit(1/50)
sigma_w_sd=0.1; sigma_w_mean=log(0.1)
message = true

# File Paths
eihr_h_ww_result_path = joinpath(
    pwd(), 
    "results", 
    "simulation-study",
    "eihr-h-ww",
    "curve-3"                   ## Change to curve-1, curve-2, curve-3 as needed
)
concrt_result_path = joinpath(
    pwd(), 
    "results", 
    "simulation-study",
    "concrt",
    "curve-3"                   ## Change to curve-1, curve-2, curve-3 as needed
)
eihr_h_ww_raw_file_path = joinpath(
    eihr_h_ww_result_path, 
    "priors"
)
concrt_raw_file_path = joinpath(
    concrt_result_path, 
    "priors"
)
if !isdir(eihr_h_ww_raw_file_path)
    mkpath(eihr_h_ww_raw_file_path)
end
if !isdir(concrt_raw_file_path)
    mkpath(concrt_raw_file_path)
end




# Paralellizing
Threads.@threads for simulation_indx in 1:1
        # Loading Data
        read_path = joinpath(
            sim_data_path,
            "simulation-seed-" * string(simulation_indx) * ".csv"
        )
        hosp_df = CSV.read(read_path, DataFrame)
        hosp_df = filter(row -> all(x -> string(x) != "NA", values(row)), hosp_df)

        # Prepping data
        hosp_df = hosp_df[:, [:time, :obs_log_mean_copiesten, :obs_hosp_count]]

        # Hosp param
        H_init_sd=0.2; log_H_init_mean=log(hosp_df.obs_hosp_count[1])
        E_init_sd=0.2; log_E_init_mean=log(hosp_df.obs_hosp_count[1] / (1/50))
        I_init_sd=0.2; log_I_init_mean=log(hosp_df.obs_hosp_count[1] / (1/50))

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

        # Presets
        data_hosp = hosp_df.obs_hosp_count
        data_wastewater = hosp_df.obs_log_mean_copiesten
        obstimes_hosp = hosp_df.time
        obstimes_wastewater = hosp_df.time
        max_obstime = max(maximum(obstimes_hosp), maximum(obstimes_wastewater))
        param_change_times = 1:7:max_obstime
    
        # EIHR-h-ww Inits and Fitting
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
        eihr_h_ww_samples = fit(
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
        eihr_h_ww_model_output = generate_pq_pp(
            eihr_h_ww_samples,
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
            eihr_h_ww_raw_file_path,
            "simulation-seed-" * string(simulation_indx)
        )
        if !isdir(raw_res_folder_name)
            mkdir(raw_res_folder_name)
        end
        CSV.write(
            joinpath(raw_res_folder_name, "pp.csv"),
            eihr_h_ww_model_output[1]
        )
        CSV.write(
            joinpath(raw_res_folder_name, "gq.csv"),
            eihr_h_ww_model_output[2]
        )
        CSV.write(
            joinpath(raw_res_folder_name, "samples.csv"),
            eihr_h_ww_model_output[3]
        )

        # concRt Fitting
        concrt_samples = fit_eirrc_closed(data_wastewater,
                          obstimes_wastewater,
                          param_change_times,
                          priors_only,
                          n_samples,
                          1,
                          1,
                          gamma_sd,
                          log_gamma_mean,
                          nu_sd,
                          log_nu_mean,
                          0.2,
                          log(1/18),
                          rho_gene_sd,
                          log_rho_gene_mean,
                          1.0,
                          0.0,
                          I_init_sd,
                          exp(log_I_init_mean),
                          0.05,
                          1.0,
                          E_init_sd,
                          exp(log_E_init_mean),
                          5.685528,
                          2.178852,
                          2.0,
                          10.0,
                          sigma_Rt_sd,
                          sigma_Rt_mean,
                          Rt_init_sd,
                          Rt_init_mean)
        concrt_model_output = generate_pp_and_gq_eirrc(concrt_samples,
                                data_wastewater,
                                obstimes_wastewater,
                                param_change_times,
                                1,
                                gamma_sd,
                                log_gamma_mean,
                                nu_sd,
                                log_nu_mean,
                                0.2,
                                log(1/18),
                                rho_gene_sd,
                                log_rho_gene_mean,
                                1.0,
                                0.0,
                                I_init_sd,
                                exp(log_I_init_mean),
                                0.05,
                                1.0,
                                E_init_sd,
                                exp(log_E_init_mean),
                                5.685528,
                                2.178852,
                                2.0,
                                10.0,
                                sigma_Rt_sd,
                                sigma_Rt_mean,
                                Rt_init_sd,
                                Rt_init_mean)
        # Saving Raw
        raw_res_folder_name = joinpath(
            concrt_raw_file_path,
            "simulation-seed-" * string(simulation_indx)
        )
        if !isdir(raw_res_folder_name)
            mkdir(raw_res_folder_name)
        end
        CSV.write(
            joinpath(raw_res_folder_name, "pp.csv"),
            concrt_model_output[1]
        )
        CSV.write(
            joinpath(raw_res_folder_name, "gq.csv"),
            concrt_model_output[2]
        )
        CSV.write(
            joinpath(raw_res_folder_name, "samples.csv"),
            concrt_model_output[3]
        )
    
    end
