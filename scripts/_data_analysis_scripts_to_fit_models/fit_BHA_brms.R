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

