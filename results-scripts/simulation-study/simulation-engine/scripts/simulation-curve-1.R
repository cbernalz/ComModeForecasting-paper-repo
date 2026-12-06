# Parallel ODE SEIIIIIIIRR simulations
library(here)
library(deSolve)
library(tidyverse)
library(foreach)
library(doParallel)


source(here("src/sim-ode.R"))

# ---- presets ----
days = 325
N = 3000000
param_change_points = seq(
  from = 1,
  to = days,
  by = 1
)
# Inits
E_inits = c(
  E = 5000
)
I_inits = c(
  I1 = 5000,
  I2 = 0,
  I3 = 0,
  I4 = 0,
  I5 = 0,
  I6 = 0,
  I7 = 0
)
H_inits = c(
  H2 = 100,
  H3 = 0,
  H4 = 0,
  H5 = 0,
  H6 = 0,
  H7 = 0,
  Hr = 0
)
R_inits = c(
  R1 = 0,
  R2 = 0,
  R = 0
)
inits = c(
  S = N - sum(E_inits, I_inits, H_inits, R_inits),
  E_inits,
  I_inits,
  H_inits,
  R_inits
)
# General Params
gamma = 1/8
nu = 7/7
x_temp = seq(
  from = 0, 
  to = 2*3.14, 
  length.out = days
)
beta_t = c(0.75*sin(x_temp[10:158])^6 + 0.88, rep(0.88, 25), 0.95*sin(x_temp[150:300]+0.35)^6 + 0.88) * (nu/7)
rho_total = 0.05
h_stage_weights = rep(1/7, 7)
f = function(scale) {
  rho = scale * h_stage_weights
  1 - prod(1 - rho) - rho_total
}
scale_opt = uniroot(f, c(0, 1))$root
rho_vec = scale_opt * h_stage_weights
rho1 = rho_vec[1]
rho2 = rho_vec[2]
rho3 = rho_vec[3]
rho4 = rho_vec[4]
rho5 = rho_vec[5]
rho6 = rho_vec[6]
rho7 = rho_vec[7]
lambda = 7/4
lambda2 = lambda
lambda3 = lambda
lambda4 = lambda
lambda5 = lambda / 2
lambda6 = lambda / 2
lambda7 = lambda / 2
lambdaR = lambda / 2
eta = 2/18
epsilon = 1/10
hosp_inf_weight = 0.5
params = c(
  gamma = gamma,
  nu1 = nu,
  nu2 = nu,
  nu3 = nu,
  nu4 = nu,
  nu5 = nu,
  nu6 = nu,
  nu7 = nu,
  rho1 = rho1,
  rho2 = rho2,
  rho3 = rho3,
  rho4 = rho4,
  rho5 = rho5,
  rho6 = rho6,
  rho7 = rho7,
  lambda2 = lambda2,
  lambda3 = lambda3,
  lambda4 = lambda4,
  lambda5 = lambda5,
  lambda6 = lambda6,
  lambda7 = lambda7,
  lambdaR = lambdaR,
  eta1 = eta,
  eta2 = eta,
  epsilon = epsilon,
  hosp_inf_weight = hosp_inf_weight
)


# --------- simulation function --------- 
run_simulation = function(seed){
  source(here("src/sim-ode.R"))
  set.seed(seed)
  out = sim_diff_system_inf_hosp(
    inits = inits,
    parameters = params,
    n_days = days,
    param_change_points = param_change_points,
    beta_t = beta_t
  )
  dumb_weights = c(0.05, 0.4, 0.8, 0.4, 0.2, 0.1, 0.05, 0.025, 0.0125)
  norm_weights = dumb_weights / sum(dumb_weights)
  comp_weights = log(norm_weights * 10e6, base = 10)
  hosp_weights = rep(0, 9)
  rho = 0.1
  tau = 1
  nb_overdispersion = 500
  burning = 25
  out = sim_diff_system_inf_hosp(
    inits = inits,
    parameters = params,
    n_days = days,
    param_change_points = param_change_points,
    beta_t = beta_t
  )
  post_out = post_proc_desolve_obj(
    out = out,
    comp_weights = comp_weights,
    hosp_weights = hosp_weights
  )
  sim_data = simulate_obs_data(post_out, seed = seed, rho = rho, sd = tau, nb_overdispersion = nb_overdispersion, burning = burning)
  
  
  # write to CSV
  out_path = here("sim-data/curve-1", paste0("simulation-seed-", seed, ".csv"))
  write_csv(
    sim_data,
    file = out_path
  )
  
  return(out_path)
}

# ---- parallel execution for 100 seeds ----
n_seeds = 100
cl = makeCluster(50)   # adjust cores
registerDoParallel(cl)

results = foreach(seed = 1:n_seeds,
                  .packages = c("tidyverse", "here", "deSolve"),
                  .export = c("run_simulation",
                              "sim_diff_system_inf_hosp",
                              "post_proc_desolve_obj",
                              "simulate_obs_data")) %dopar% {
                                run_simulation(seed)
                              }

stopCluster(cl)

print("Finished all simulations.")
