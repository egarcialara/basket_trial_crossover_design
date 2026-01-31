# -----------------
# Indep. analysis
init.indep.crossover <- function(priors.indep){

          dataset_ <- generate.subtrial.ABBA(0.)
          
          df_2 <- transform(dataset_, Visit_Int = interaction(Visit_type, Intervention, drop=TRUE))

          m.brms.indep.empty <- brms::brm(
            Y ~ 1 + Visit_Int + Period + (1|subj_id),
            data = df_2,
            prior = priors.indep,
            chains = 0
          )

    return(m.brms.indep.empty)

}

# parallel
init.indep.parallel <- function(dataset_, priors.indep){
  
  dataset_ <- generate.subtrial.ABBA(0.) %>% filter(Period==0)
  
  df_2 <- transform(dataset_, Visit_Int = interaction(Visit_type, Intervention, drop=TRUE))
  
  m.brms.indep.empty <- brms::brm(
    Y ~ 1 + Visit_Int + (1|subj_id),
    data = df_2,
    # prior = priors.nex,
    chains = 0
  )
  
  return(m.brms.indep.empty)
  
}


# -----------------
# BHA
init.bha <- function(priors.bha, stanvars=NULL){
    "
    Initialize brms model, by running brms
    - for one datafile (does not matter)
    - with specific priors (does matter)
    - with chains=0 (no need to draw posteriors)
    "
    # res.stratified <- read.fit2list.stratified(
    #     filename.fit2list.lmer=file.path(PATH_RESULTS, 
    #         "outcome_6_0.4-0.4-0.4-0-0-0_n20_run.NEX.brms.RData"),
    #     i=1,
    #     nb=6) #nb doesnt matter for empty model here

      df.stratified <- data.frame(
        x.means = rnorm(n=6),# res.stratified$mean,
        x.ses = abs(rnorm(n=6)), #res.stratified$se,
        substudy = paste0("substudy_", c(1:6))
      )
      
      m.brms.empty <- brms::brm(x.means|se(x.ses) ~ 1 + (1|substudy),
                                data = df.stratified,
                                prior = priors.bha,
                                chains = 0,
                                stanvars=stanvars)

      return(m.brms.empty)  

  }



# -----------------
# -----------------
# EXNEX
init.exnex <- function(){
  rstan_model=NA
  stan_scripts_file = file.path(BASE_DIR, "scripts/data_analysis/", "nex_exnex-stan.stan")
  rstan_model <- rstan::stan_model(file=stan_scripts_file)
  # saveRDS(rstan_model, file.path(BASE_DIR, "data_analysis/saved_models/", "model_EXNEX_2step_stan.RDS"))
  return(rstan_model)
  }

