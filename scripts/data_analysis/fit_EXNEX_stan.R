

# -----------------------------------------------------------------------------
# -- FIT --
# -----------------------------------------------------------------------------
fit.EXNEX.stan <- function(df.stratified, 
                                rstan_model,
                                pMix,
                                sd_V_scale,
                                ...){

  '
  Requires:

  - func.run.rstan (with model.stan.NEX)

  - rstan model, with
  stan_script = file.path(base_dir, "data_analysis/scripts/stan", "nex_exnex-stan.stan")
  model.stan.EX <- rstan::stan_model(file=stan_script)

  '

  data.nex_exnex <- create.stan.data.2step(
    Y=df.stratified$x.means, 
    se=df.stratified$x.ses,
    pMix=pMix,
    sd_V_scale=sd_V_scale,
    ...)


  stan.fit_ <- func.run.rstan(
    model_=rstan_model,
    data_=data.nex_exnex,
    chains=4, warmup=2000, iter=4000)


  return(stan.fit_)
}

# -----------------------------------------------------------------------------
# -- FIT 2 LIST --
# -----------------------------------------------------------------------------
fit2list.EXNEX.stan <- function(df_, fit_, k, i){
  list_k=list()
  
  a <- unlist(df_[[paste0("mu[",k,"]")]])

  # Values
  hdi95 = HDIofMCMC(a)
  list_k[["mean"]] = unlist(mean(a))
  list_k[["se"]] = unlist(sd(a))
  list_k[["lb_95"]] = unlist(hdi95[1])
  list_k[["ub_95"]] = unlist(hdi95[2])
  list_k[["prob_>0"]] = sum(a>0) / length(a)
  list_k[["n_sim"]] = i

  return(list_k)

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


HDIofMCMC <- function( sampleVec , credMass=0.95 ) {
  # Computes highest density interval from a sample of representative values,
  #   estimated as shortest credible interval.
  # Arguments:
  #   sampleVec
  #     is a vector of representative values from a probability distribution.
  #   credMass
  #     is a scalar between 0 and 1, indicating the mass within the credible
  #     interval that is to be estimated.
  # Value:
  #   HDIlim is a vector containing the limits of the HDI
  sortedPts = sort( sampleVec )
  ciIdxInc = ceiling( credMass * length( sortedPts ) )
  nCIs = length( sortedPts ) - ciIdxInc
  ciWidth = rep( 0 , nCIs )
  for ( i in 1:nCIs ) {
    ciWidth[ i ] = sortedPts[ i + ciIdxInc ] - sortedPts[ i ]
  }
  HDImin = sortedPts[ which.min( ciWidth ) ]
  HDImax = sortedPts[ which.min( ciWidth ) + ciIdxInc ]
  HDIlim = c( HDImin , HDImax )
  return( HDIlim )
}


# ---------------------------------------------------------------------.

create.stan.data.2step <- function(
  # data
  Y,
  se,
  # general
  sd_V_nu=0, 
  sd_V_scale=1,
  Intercept_mean=0,
  Intercept_sd=10,
  Intercept_nex_mean=0,
  Intercept_nex_sd=10,
  pMix=0.5,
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

# ----------------------------------------------------------------------.
















