

# # -----------------------------------------
# # Run example
# set.seed(i)
# df_trial <- generate.nb.trial(
#     n_subj=20, 
#     nb=6,
#     beta_0 = 0,
#     b_period = 0.06,
#     ptt_str = ptt_str,
#     var_b0_i=0.667,
#     var_e_ijk=0.333,
#     n_periods=2,
#     n_visits=5   # include baseline
# )

# df_trial$n_sim <- i

# # 3) save (or append)
# write.table(x=df_trial,
#             file=name_df_saved,
#             append=TRUE, sep=",", row.names=FALSE,
#             col.names=!file.exists(name_df_saved))


# # -------------------------------------------




# Global





# -------------------------------------------
# -------------------------------------------

generate.trial <- function(){
  
  '
  Create NB subtrials
  And bind them together in one data frame
  
  
  - K: number of substudies

  '

  df_trial=NULL
  for(j in seq_len(K)){
    
    # Create subtrial
    df_subtrial <- generate.subtrial.ABBA(b_treatment=LIST_TRUE_THETA[j])
    df_subtrial$substudy_id <- paste0("substudy_", j)
    
    # Join to common table
    if(is.null(df_trial)){df_trial <- df_subtrial
    }else{df_trial <- rbind(df_trial, df_subtrial)}

  }
  
  # Unique patient identifiers across all substudies
  df_trial$subj_id <- rep(c(1:(N_SUBJ*K)), each=N_VISITS*N_PERIOD)
  
  
  return(df_trial)
  
  
}
  
  





generate.subtrial.ABBA <- function(b_treatment){
  
    '
    Creates a "observation Y" column from fixed effects (intervention, period)
    and random effects (subject, residual)
    
    '
  
  
    # ---------------------------------------------------------------------
    # Create base tables with interventions, subjects, etc.
    # (rows) n_subj x n_visits
  
    # splitting patients into sequences
    n_subj.AB <- ceiling(N_SUBJ/2)
    n_subj.BA <- trunc(N_SUBJ/2)
  
    # the dataframe
    df_subtrial <- data.frame(
      subj_id = rep(seq_len(N_SUBJ), each=N_VISITS*N_PERIOD),
      Visit_type = rep(c("Baseline", paste0("visit_", c(2:N_VISITS))),
                       times=N_SUBJ*N_PERIOD),
      Period = rep(rep(c(0, 1), each=N_VISITS), times=N_SUBJ),
      Intervention = c(rep(rep(c(0, 1), each=N_VISITS), times=n_subj.AB), 
                       rep(rep(c(1, 0), each=N_VISITS), times=n_subj.BA))
    )
  
    df_subtrial$Intervention = ifelse(
      df_subtrial$Visit_type == "Baseline", 0, df_subtrial$Intervention)
    
  
    # ---------------------------------------------------------------------
    # Add observations
    # (compound symmetry)
    
    # ----- baseline -----
    df_subtrial$Y = BETA_0
    
    
    # ----- period effect -----
    df_subtrial$Y = ifelse(df_subtrial$Period==0, df_subtrial$Y + B_PERIOD, df_subtrial$Y)
    
    
    
    # ----- treatment effect -----
    # the treatment value only on intervention 1
    df_subtrial$trt.effect = ifelse(df_subtrial$Intervention==1 & df_subtrial$Visit_type != "Baseline",
                                    b_treatment, 0)
    # trt. trajectory, adding one 0 for the baseline
    df_subtrial$trt.perc.of.value = rep(
      c(0, TREATMENT.EFFECT.PERC), times=N_VISITS*N_PERIOD) 
    
    # get actual observed effect at each visit
    df_subtrial$Y = df_subtrial$Y + (
      df_subtrial$trt.effect * df_subtrial$trt.perc.of.value)
    
    
  
    # ----- Subject (Random) effect -----
    z1 = rnorm(n=N_SUBJ)
    u_i = sqrt(VAR_B0_i)*z1 + 0  # legacy
    df_subtrial$u_i = rep(u_i, each=N_VISITS*N_PERIOD)
    df_subtrial$Y = df_subtrial$Y + df_subtrial$u_i  
  
    
    
    # ---- Residual (Random) ----
    df_subtrial$e_ijk = rnorm(nrow(df_subtrial), mean = 0, sd = sqrt(VAR_E_ijk))
    df_subtrial$Y = df_subtrial$Y + df_subtrial$e_ijk  
  
  
    
    
  
    # ---------------------------------------------------------------------
    # Final clean + return
    
    # as factor
    df_subtrial$Intervention = as.factor(df_subtrial$Intervention)
    df_subtrial$Period = as.factor(df_subtrial$Period)
    
    # selected columns + order
    colnames_ <- c("subj_id", "Intervention", "Period", "Visit_type", "Y")
    df_subtrial <- df_subtrial[colnames_]
  
  
    return(df_subtrial)
  
}







