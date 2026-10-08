
f.create.basket.trial.DEFAULT.VALUES <- function(){
  N_SUBSTUDIES = 6
  N_SUBJECTS = rep(20, N_SUBSTUDIES)
  N_PERIODS = 2
  N_VISITS = 5#rep(5, N_SUBSTUDIES)
  N_VISITS_TRIAL = N_VISITS*2
  DICT.TRAJECTORIES = c(0, 0.25,  0.5, 0.75, 1)


  BETA_0 = 0
  BETA_PERIOD = 0.06

  TRUE.TRT.EFFECT = rep(0.4, 6)
  TRUE.TRT.EFFECT_STR = ptt_to_ptt_str(TRUE.TRT.EFFECT)

  VAR_B0_i = 0.667 # shared between substudies
  VAR_E_ijk = 0.333 # shared between substudies
}




# -------------------------------------------------------------------------
# -------------------------------------------------------------------------
f.create.basket.trial <- function(i=123, time.start=NULL){

  set.seed(i)
  
  # Assert
  if(length(DICT.TRAJECTORIES)!=N_VISITS){errorCondition("ERROR: Specify trajectory correctly.")}
  
  # Create subtrials
  df.subtrial.list = lapply(1:N_SUBSTUDIES, f.create.subtrial, i=i)
  
  # Join substudies
  df.trial.all <- do.call(rbind, df.subtrial.list)
  
  # give unique identifiers to subjects
  df.trial.all$subj_id = rep(c(1:sum(N_SUBJECTS)), each=N_VISITS_TRIAL)
  df.trial.all$subj_id = factor(df.trial.all$subj_id )
  
  # and identifyiers for simulation
  df.trial.all$i = i
  df.trial.all$time = time.start
  
  return(df.trial.all)
}




# -------------------------------------------------------------------------
# -------------------------------------------------------------------------
f.create.subtrial <- function(k, i){
  
  # set.seed(k*1000000+i)
  # ----------------------------------
  # Design elements
  df.trial = data.frame(
    substudy_id = paste0("substudy_", rep(k, times=N_SUBJECTS[k]*N_VISITS_TRIAL)),
    subj_id = rep(1:(N_SUBJECTS[k]), each=N_VISITS_TRIAL),
    Period = rep(rep(c(0, 1), each=N_VISITS), times=N_SUBJECTS[k]),
    Visit_type = rep(rep(paste0("visit_", 1:N_VISITS), 2), N_SUBJECTS[k])
  )
  
  ns.AB <- ceiling(N_SUBJECTS[k]/2)
  ns.BA <- trunc(N_SUBJECTS[k]/2)
  df.trial$Sequence = ifelse(df.trial$subj_id <= (ns.AB), 0, 1) # AB = 0; 
  df.trial$Intervention = ifelse(
    (df.trial$Sequence==0 & df.trial$Period==1) | (df.trial$Sequence==1 & df.trial$Period==0), # A = 0;
    1, 0
  )
  
  # ----------------------------------
  # Fixed effects
  df.trial$Y = BETA_0
  df.trial$Y = df.trial$Y + df.trial$Period*BETA_PERIOD
  df.trial$Y = df.trial$Y + df.trial$Intervention*rep(DICT.TRAJECTORIES, N_SUBJECTS[k])*TRUE.TRT.EFFECT[k]
  
  
  # ----------------------------------
  # Variances
  ## subject-level random effect (Same across trial)
  bb = rnorm(n=N_SUBJECTS[k], mean=c(0), sd=sqrt(VAR_B0_i))
  df.trial$Y = df.trial$Y + rep(bb, each=N_VISITS_TRIAL)
  
  ## residual variance
  df.trial$Y = df.trial$Y + rnorm(nrow(df.trial), mean = 0, sd = sqrt(VAR_E_ijk))
  
  # ----------------------------------
  # Factors
  df.trial$Sequence = factor(df.trial$Sequence)
  df.trial$Period = factor(df.trial$Period)
  df.trial$Intervention = factor(df.trial$Intervention)
  df.trial$Visit_type = ifelse(df.trial$Visit_type=="visit_1", "visit_baseline", df.trial$Visit_type)
  df.trial$Visit_type = factor(df.trial$Visit_type, levels=c("visit_baseline", paste0("visit_", 2:N_VISITS)))

  
  return(df.trial)
}





