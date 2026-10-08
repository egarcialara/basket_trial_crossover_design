
# -----------------------------------------------------------------------------
# -- FIT --
# -----------------------------------------------------------------------------
fit.lmer <- function(df_){

  # Reading from file sometimes does not keep the factor
  n_visits <- length(unique(df_$Visit_type)) 
  df_$Sequence = factor(df_$Sequence)
  df_$Period = factor(df_$Period)
  df_$Intervention = factor(df_$Intervention)
  df_$Visit_type = ifelse(df_$Visit_type=="visit_1", "visit_baseline", df_$Visit_type)
  df_$Visit_type = factor(df_$Visit_type, levels=c("visit_baseline", paste0("visit_", 2:n_visits)))

  # Formula + run lmer
  formula_ = "Y ~ 1 + Visit_type*Intervention + Period + (1 | subj_id)"

  if(length(unique(df_$Period))==1){formula_ = stringr::str_replace(formula_, "\\+ Period ", "")}
  if(n_visits==1){formula_ = stringr::str_replace(formula_, "Visit_type\\* ", "")}

  lmm_ <- lme4::lmer(as.formula(formula_), data = df_)
  return(lmm_)
}

