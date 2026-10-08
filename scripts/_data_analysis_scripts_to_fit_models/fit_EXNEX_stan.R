

# -----------------------------------------------------------------------------
# -- FIT --
# -----------------------------------------------------------------------------
fit.EXNEX.stan <- function(df_, 
                                rstan_model,
                                pMix,
                                sd_V_scale,
                                Intercept_sd,
                                Intercept_nex_sd,
                                ...){

  
  '
  Requires:

  - values for the priors (0.5, 1, 10, 10, respectively)
  - create.stan.data.2step (below; from dataframe to stan input format)
  - func.run.rstan (below)
  - rstan model, with
        stan_script = file.path(base_dir, "data_analysis/scripts/stan", "nex_exnex-stan.stan")
        model.stan.EX <- rstan::stan_model(file=stan_script)

  '

  data.nex_exnex <- create.stan.data.2step(
    Y=df_$x.means, 
    se=df_$x.ses,
    pMix=pMix,
    sd_V_scale=sd_V_scale,
    Intercept_sd=Intercept_sd,
    Intercept_nex_sd=Intercept_nex_sd,
    ...)


  stan.fit_ <- func.run.rstan(
    model_=rstan_model,
    data_=data.nex_exnex,
    chains=4, warmup=2000, iter=4000)


  return(stan.fit_)
}








#######################################################################
# helper functions for EXNEX
#######################################################################



# run stan
func.run.rstan <- function(model_, data_, iter=4000, warmup=2000,
                           chains=4, cores=4, seed=234235,
                           verbose=FALSE, refresh=0, ...){
  # Run rstan with given model and data
  
  stan.fit <- rstan::sampling(
                model_,
                data=data_,
                warmup=warmup,
                iter=iter, chains=chains,
                cores=cores,
                seed=seed,
                verbose=verbose,
                refresh=refresh
                )

  return(stan.fit)
}



# ---------------------------------------------------------------------.
# ----------------------------------------------------------------------.


create.stan.data.2step <- function(
  # data
  Y,
  se,
  sd_V_nu=3, 
  sd_V_scale,#=1,
  Intercept_mean=0,
  Intercept_sd,#=10,
  Intercept_nex_mean=0,
  Intercept_nex_sd,#=10,
  pMix,#=0.5,
  ...
){

  # Create list to serve as input for rstan
  N = length(Y)
  df_trial_for_rstan <- list(
    # General group indeces for stan
    N = N,
    # Data
    Y = Y,
    se = se,
    # Parameters
    Intercept_mean=Intercept_mean,
    Intercept_sd=Intercept_sd,
    sd_V_nu=sd_V_nu, 
    sd_V_scale=sd_V_scale,
    Intercept_nex_mean=Intercept_nex_mean,
    Intercept_nex_sd=Intercept_nex_sd,
    # EXNEX
    pMix=rep(pMix, N) 
  )
  return(df_trial_for_rstan)
}













