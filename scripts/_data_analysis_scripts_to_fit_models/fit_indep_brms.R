

# -----------------------------------------------------------------------------
# -- FIT --
# -----------------------------------------------------------------------------
fit.indep.brms <- function(df_, m.brms.indep.empty, ...){

  m.brms.indep.empty.copy <- m.brms.indep.empty


  # Reading from file sometimes does not keep the order
  n_visits <- length(unique(df_$Visit_type)) 
  df_$Sequence = factor(df_$Sequence)
  df_$Period = factor(df_$Period)
  df_$Intervention = factor(df_$Intervention)
  df_$Visit_type = ifelse(df_$Visit_type=="visit_1", "visit_baseline", df_$Visit_type)
  df_$Visit_type = factor(df_$Visit_type, levels=c("visit_baseline", paste0("visit_", 2:n_visits)))
  
  df_2 <- df_[!is.na(df_$Y),]
  df_2$Y = as.numeric(df_2$Y)
  # df_2 <- transform(df_2, Visit_Int = interaction(Visit_type, Intervention, drop=TRUE))
  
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


