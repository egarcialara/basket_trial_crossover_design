
# -----------------------------------------------------------------------------
# -- FIT --
# -----------------------------------------------------------------------------
fit.lmer <- function(df_){


  if(length(df_$Period == 1)){
    # --------- parallel (1 period) ---------------
    # Simplify model when there is only one visit
      n_visits <- length(unique(df_$Visit_type)) 
      if (n_visits <= 1) {
        lmm_ <- lme4::lmer(Y ~ 1 + Intervention + 
                      (1 | subj_id ),
                    data = df_ )
        return(lmm_)
      }
      
      # Lmer
      df_2 <- transform(df_, Visit_Int = interaction(Visit_type, Intervention, drop=TRUE))
      lmm_ <- lme4::lmer(Y ~ 1 + Visit_Int + 
                    (1 | subj_id),
                  data = df_2)
      return(lmm_)
  
  

  } else{
  # --------- crossover (2 periods) ---------------
  # Simplify model when there is only one visit
  n_visits <- length(unique(df_$Visit_type))
  if (n_visits <= 1) {
    lmm_ <- lme4::lmer(Y ~ 1 + Intervention + Period + 
                   (1 | subj_id ),
                    data = df_ )
    return(lmm_)
  }
  
  # Else
  df_2 <- transform(df_, Visit_Int = interaction(Visit_type, Intervention, drop=TRUE))
  lmm_ <- lme4::lmer(Y ~ 1 + Visit_Int + Period +
                 (1 | subj_id),
               data = df_2)
  return(lmm_)
  }

}

# -----------------------------------------------------------------------------
# -- FIT 2 LIST (substudies) --
# -----------------------------------------------------------------------------
fit2list.lmer <- function(fit_, i, nvs){
  "
  nvs = number of visits considered in theta estimation
  nvs_t = all visits (-baseline + first visit + visits used in theta estimation)
  " 
  
  list_k=list()
  
  nvs_t = nvs - 1  # minus baseline
  n0 = 1           # first rep. measure not used
  n1 = nvs_t - 1   # effect based on the last n-1 measures

  # Contrasts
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
  mean_ = summary(emm.contrast)["estimate"][,1]
  se_ = summary(emm.contrast)["SE"][,1]

  # Values
  list_k[["mean"]] <- mean_
  list_k[["se"]] <- se_
  list_k[["lb_95"]] <- mean_ - 1.96*se_
  list_k[["ub_95"]] <- mean_ + 1.96*se_
  list_k[["prob_>0"]] = summary(emm.contrast)["p.value"][,1] # name in list to be the same with other methods...
  list_k[["n_sim"]] = i

  return(list_k)
}


# -----------------------------------------------------------------------------
# -- RUN --
# -----------------------------------------------------------------------------
run.lmer.stratified <- function(df_trial_i, i, list_res_=NULL, ...){
  
  nb = length(unique(df_trial_i$substudy_id))
  
  
  if(is.null(list_res_)){
    # empty list
    list.0 = list(mean=c(),se=c(),lb_95=c(),ub_95=c(),`prob>0`=c(),n_sim=c())
    list_res_ <- rep(list(list.0), K)
    names(list_res_) <- paste0("substudy_", c(1:nb))
  }
  
  
  for(k in 1:nb){
    df_ <- df_trial_i %>% filter(substudy_id==paste0("substudy_", k))
    nvs = length(unique(df_$Visit_type))
    
    # analysis - substudies
    fit_ <- fit.lmer(df_)
    
    # read results for substudy k
    list_k <- fit2list.lmer(fit_=fit_, i=1, nvs=nvs)
    
    # append to list
    for (name in names(list_res_[[paste0("substudy_", k)]])) {
      list_res_[[paste0("substudy_", k)]][[name]] <- c(
        list_res_[[paste0("substudy_", k)]][[name]], 
        list_k[[name]])
    }
  }

  # -------------------------------------------------------
  return(list_res_)

}
















