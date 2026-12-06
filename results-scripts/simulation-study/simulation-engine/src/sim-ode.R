library(deSolve)
library(tidyverse)

get_r0 = function(parameters, beta_t, param_change_points){
  next_generation_fnx = function(parameters, curr_beta){
    with(as.list(parameters), {
      f_matrix = matrix(
        data = 0,
        nrow = 14,
        ncol = 14
      )
      v_matrix = matrix(
        data = 0,
        nrow = 14,
        ncol = 14
      )
      f_matrix[1,2:8] = curr_beta
      f_matrix[1,9:14] = curr_beta * hosp_inf_weight
      
      v_matrix[1,1] = gamma
      v_matrix[2,1] = -gamma
      v_matrix[2,2] = nu1
      v_matrix[3,2] = -nu1 * (1 - rho1)
      v_matrix[3,3] = nu2
      v_matrix[4,3] = -nu2 * (1 - rho2)
      v_matrix[4,4] = nu3
      v_matrix[5,4] = -nu3 * (1 - rho3)
      v_matrix[5,5] = nu4
      v_matrix[6,5] = -nu4 * (1 - rho4)
      v_matrix[6,6] = nu5
      v_matrix[7,6] = -nu5 * (1 - rho5)
      v_matrix[7,7] = nu6
      v_matrix[8,7] = -nu6 * (1 - rho6)
      v_matrix[8,8] = nu7
      v_matrix[9,2] = -nu1 * rho1
      v_matrix[9,9] = lambda2
      v_matrix[10,3] = -nu2 * rho2
      v_matrix[10,9] = -lambda2
      v_matrix[10,10] = lambda3
      v_matrix[11,4] = -nu3 * rho3
      v_matrix[11,10] = -lambda3
      v_matrix[11,11] = lambda4
      v_matrix[12,5] = -nu4 * rho4
      v_matrix[12,11] = -lambda4
      v_matrix[12,12] = lambda5
      v_matrix[13,6] = -nu5 * rho5
      v_matrix[13,12] = -lambda5
      v_matrix[13,13] = lambda6
      v_matrix[14,7] = -nu6 * rho6
      v_matrix[14,13] = -lambda6
      v_matrix[14,14] = lambda7
      
      v_matrix_inv = solve(v_matrix)
      k = f_matrix %*% v_matrix_inv
      eig_vals = eigen(k)$values
      
      r0 = max(Re(eig_vals))
      return(r0)
    })
  }
  r0_vec = sapply(beta_t, function(b) next_generation_fnx(parameters, b))
  r0_df = tibble(beta_t = beta_t, r0 = r0_vec)
  return(r0_df)
}
sim_diff_system_inf_hosp = function(inits, parameters, n_days, param_change_points, beta_t){
  r0_df = get_r0(
    parameters,
    beta_t,
    param_change_points
  )
  diff_system = function(time, state, parameters){
    curr_beta = approx(
      x = param_change_points,
      y = r0_df$beta_t,
      xout = time,
      method = "constant",
      f = 0,
      rule = 2
    )$y
    curr_r0 = approx(
      x = param_change_points,
      y = r0_df$r0,
      xout = time,
      method = "constant",
      f = 0,
      rule = 2
    )$y
    with(
      as.list(c(state, parameters, beta = curr_beta)),{
        I = I1 + I2 + I3 + I4 + I5 + I6 + I7
        H = H2 + H3 + H4 + H5 + H6 + H7
        N = S + 
          E + 
          I + 
          H + Hr + 
          R1 + R2 + R
        dS = (epsilon * R) - ((beta/N) * (I + hosp_inf_weight*H) * S)
        dE = ((beta/N) * (I + hosp_inf_weight*H) * S) - (gamma * E)
        dI1 = (gamma * E) - (nu1 * I1)
        dI2 = (nu1 * (1 - rho1) * I1) - (nu2 * I2)
        dI3 = (nu2 * (1 - rho2) * I2) - (nu3 * I3)
        dI4 = (nu3 * (1 - rho3) * I3) - (nu4 * I4)
        dI5 = (nu4 * (1 - rho4) * I4) - (nu5 * I5)
        dI6 = (nu5 * (1 - rho5) * I5) - (nu6 * I6)
        dI7 = (nu6 * (1 - rho6) * I6) - (nu7 * I7)
        dH2 = (nu1 * rho1 * I1) - (lambda2 * H2)
        dH3 = (nu2 * rho2 * I2) + (lambda2 * H2) - (lambda3 * H3)
        dH4 = (nu3 * rho3 * I3) + (lambda3 * H3) - (lambda4 * H4)
        dH5 = (nu4 * rho4 * I4) + (lambda4 * H4) - (lambda5 * H5)
        dH6 = (nu5 * rho5 * I5) + (lambda5 * H5) - (lambda6 * H6)
        dH7 = (nu6 * rho6 * I6) + (lambda6 * H6) - (lambda7 * H7)
        dHr = (nu7 * rho7 * I7) + (lambda7 * H7) - (lambdaR * Hr)
        dR1 = (nu7 * (1 - rho7) * I7) + (lambdaR * Hr) - (eta1 * R1)
        dR2 = (eta1 * R1) - (eta2 * R2)
        dR = (eta2 * R2) - (epsilon * R)
        
        rt = curr_r0 * (S / N)
        
        return(
          list(c(dS, dE, 
                 dI1, dI2, dI3, dI4, dI5, dI6, dI7, 
                 dH2, dH3, dH4, dH5, dH6, dH7, dHr, 
                 dR1, dR2, dR), r0 = curr_r0, rt = rt)
        )
      }
    )
  }
  out = ode(
    y = inits,
    times = 1:n_days,
    func = diff_system,
    parms = parameters
  )
  return(out)
}


post_proc_desolve_obj = function(out, comp_weights, hosp_weights){
  out_df = out %>%
    as_tibble() %>%
    mutate(
      I_total = I1 + I2 + I3 + I4 + I5 + I6 + I7,
      H_total = H2 + H3 + H4 + H5 + H6 + H7,
      N = S + E + I_total + H_total + Hr + R1 + R2 + R,
      total_conc_I1 = 10^(comp_weights[1]) * I1 / N,
      total_conc_I2 = 10^(comp_weights[2]) * I2 / N,
      total_conc_I3 = 10^(comp_weights[3]) * I3 / N,
      total_conc_I4 = 10^(comp_weights[4]) * I4 / N,
      total_conc_I5 = 10^(comp_weights[5]) * I5 / N,
      total_conc_I6 = 10^(comp_weights[6]) * I6 / N,
      total_conc_I7 = 10^(comp_weights[7]) * I7 / N,
      total_conc_H2 = 10^(comp_weights[2] + hosp_weights[2]) * H2 / N,
      total_conc_H3 = 10^(comp_weights[3] + hosp_weights[3]) * H3 / N,
      total_conc_H4 = 10^(comp_weights[4] + hosp_weights[4]) * H4 / N,
      total_conc_H5 = 10^(comp_weights[5] + hosp_weights[5]) * H5 / N,
      total_conc_H6 = 10^(comp_weights[6] + hosp_weights[6]) * H6 / N,
      total_conc_H7 = 10^(comp_weights[7] + hosp_weights[7]) * H7 / N,
      total_conc_Hr = 10^(comp_weights[8] + hosp_weights[8]) * Hr / N,
      total_conc_R1 = 10^(comp_weights[8]) * R1 / N,
      total_conc_R2 = 10^(comp_weights[9]) * R2 / N,
      total_conc = total_conc_I1 + total_conc_I2 + total_conc_I3 + total_conc_I4 +
        total_conc_I5 + total_conc_I6 + total_conc_I7 +
        total_conc_H2 + total_conc_H3 + total_conc_H4 +
        total_conc_H5 + total_conc_H6 + total_conc_H7 + total_conc_Hr +
        total_conc_R1 + total_conc_R2
    ) %>%
    mutate(across(everything(), as.numeric))
  return(out_df)
}


simulate_obs_data = function(true_gene_counts, seed, rho, sd, nb_overdispersion, burning = 0){
  set.seed(seed)
  sim_data <- true_gene_counts %>% 
    mutate(log_genes_mean = log(total_conc) + log(rho)) %>%
    rowwise() %>%
    mutate(
      obs_log_gene_copies1 = log_genes_mean  + (sd * rnorm(1)),
      obs_log_gene_copies2 = log_genes_mean  + (sd * rnorm(1)),
      obs_log_gene_copies3 = log_genes_mean  + (sd * rnorm(1)),
      obs_log_gene_copies4 = log_genes_mean  + (sd * rnorm(1)),
      obs_log_gene_copies5 = log_genes_mean  + (sd * rnorm(1)),
      obs_log_gene_copies6 = log_genes_mean  + (sd * rnorm(1)),
      obs_log_gene_copies7 = log_genes_mean  + (sd * rnorm(1)),
      obs_log_gene_copies8 = log_genes_mean  + (sd * rnorm(1)),
      obs_log_gene_copies9 = log_genes_mean  + (sd * rnorm(1)),
      obs_log_gene_copies10 = log_genes_mean + (sd * rnorm(1))) %>%
    mutate(obs_log_mean_copiesten = log((exp(obs_log_gene_copies1) + exp(obs_log_gene_copies2) + exp(obs_log_gene_copies3) +
                                           exp(obs_log_gene_copies4) + exp(obs_log_gene_copies5) + exp(obs_log_gene_copies6) +
                                           exp(obs_log_gene_copies7) + exp(obs_log_gene_copies8) + exp(obs_log_gene_copies9) +
                                           exp(obs_log_gene_copies10))/10),
           obs_log_mean_copiesthree = log((exp(obs_log_gene_copies1) + exp(obs_log_gene_copies2) + exp(obs_log_gene_copies3))/3)) %>%
    mutate(
      obs_hosp_count = rnbinom(n = n(), mu = H_total, size = nb_overdispersion)
    ) %>%
    filter(
      time > burning
    ) %>%
    mutate(
      time = time - burning
    )
  
  return(sim_data)
}