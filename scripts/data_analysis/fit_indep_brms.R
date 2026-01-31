

# -----------------------------------------------------------------------------
# -- FIT --
# -----------------------------------------------------------------------------
# func.run.rstan with model.stan.NEX
# read.fit2list.stratified



fit.indep.brms <- function(df_, m.brms.indep.empty, ...){

  m.brms.indep.empty.copy <- m.brms.indep.empty
  
  df_2 <- transform(df_, Visit_Int = interaction(Visit_type, Intervention, drop=TRUE))
  
  m.brm.nex <-  update(m.brms.indep.empty.copy,
                       newdata = df_2,
                       iter = 4000,
                       # stanvars=stanvars,
                       recompile=FALSE,
                       verbose=FALSE,
                       refresh=0,
                       cores=4,
                       chains=4
  )
  
  return(m.brm.nex)
}



# -----------------------------------------------------------------------------
# -- FIT 2 LIST (substudies) --
# -----------------------------------------------------------------------------
fit2list.indep.brms <- function(fit_, list_k, i, nvs){
  
  nvs_t = nvs - 1  # minus baseline
  n0 = 1           # first rep. measure not used
  n1 = nvs_t - 1   # effect based on the last n-1 measures
  
  
  
  indiv.res.df <- as.data.frame(fixef(fit_))


  # Equivalent to emmeans; for testing purposes
  df.draws <- fit_ %>%
    tidybayes::spread_draws(`b_Visit_Intvisit_3.1`, `b_Visit_Intvisit_4.1`, `b_Visit_Intvisit_5.1`) %>%
    dplyr::mutate(values = (`b_Visit_Intvisit_3.1` + `b_Visit_Intvisit_4.1` + `b_Visit_Intvisit_5.1`)/3)
    
  a <- unlist(df.draws$values)

  emm.grid <- emmeans(fit_, specs=  ~ Visit_Int,
                      lmer.df="satterthwaite", #"kenward-roger",
                      weights = "proportional")
  # contrast with 0's for baselines, -1 for intervention A, 1 for intervention B
  # 0 (baseline), repeat 0 nn times (eg. first visit) x 2 (intA and intB)
  custom.contrast <- list(visits_avg = c(
    0, 
    rep(0, n0), rep(-1, n1),
    rep(0, n0), rep(1, n1))/n1)
  
  emm.contrast <- contrast(emm.grid, custom.contrast)

  # Values
  list_k[["mean"]] <- summary(as.mcmc(emm.contrast))$statistics["Mean"][[1]]
  list_k[["se"]] <- summary(as.mcmc(emm.contrast))$statistics["SD"][[1]]
  list_k[["lb_95"]] <- summary(emm.contrast)["lower.HPD"][,1]
  list_k[["ub_95"]] <- summary(emm.contrast)["upper.HPD"][,1]
  list_k[["prob_>0"]] <- sum(a>0) / length(a)
  list_k[["n_sim"]] = i

  return(list_k)
}


