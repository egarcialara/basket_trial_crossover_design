# -----------------------------------------------------------------------------
# -- FIT --
# -----------------------------------------------------------------------------
fit.BHA.brms <- function(df_,
                        m.brms.empty,
                        priors,
                        ...){
  
  m.brms.empty.copy <- m.brms.empty
  m.brm <- update(m.brms.empty.copy,
                    newdata = df_,
                    prior = priors,
                    iter = 4000,
                    recompile=FALSE,
                    verbose=FALSE,
                    refresh=0
                  )

  return(m.brm)
}

# -----------------------------------------------------------------------------
# -- FIT 2 LIST --
# -----------------------------------------------------------------------------
fit2list.BHA.brms <- function(fit_, k, i){

  indiv.res.df <- as.data.frame(coef(fit_)$substudy)

  df.draws <- fit_ %>%
    tidybayes::spread_draws(r_substudy[substudy,var], b_Intercept) %>%
    dplyr::mutate(values = b_Intercept + r_substudy)
  a <- unlist(df.draws[df.draws$substudy==paste0("substudy_",k), "values"]) 

  
  # Values  
  list_k = list()
  list_k[["mean"]] <- indiv.res.df[k,1]
  list_k[["se"]] <- indiv.res.df[k,2]
  list_k[["lb_95"]] <- indiv.res.df[k,3]
  list_k[["ub_95"]] <- indiv.res.df[k,4]
  list_k[["prob_>0"]] <- sum(a>0) / length(a)
  list_k[["n_sim"]] <- i
    
  return(list_k)
}



