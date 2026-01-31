# -----------------------------------------------------------------------------
# -- FIT --
# -----------------------------------------------------------------------------
fit.adaptive.lasso.step1 <- function(df_, ...){
  
  # First step
  
  ## Run lmer for each substudy; collect results
  res.lmer.stratified <- run.lmer.stratified(df_, i=1)
  res.lmer.stratified$overall = NULL  # remove overall if exists
  mean.theta.per.substudy <- unlist(lapply(res.lmer.stratified, "[[", "mean"))
  
  ## Make matrix 
  ## - value is difference of ROW substudy minus the value of the COL substudy
  ## (but it is made symmetric with the abs)
  mat.theta.diff <- abs(outer(mean.theta.per.substudy, mean.theta.per.substudy, "-"))
  
  return(list(mat=mat.theta.diff, res=res.lmer.stratified))
}



fit.adaptive.lasso.step2 <- function(
    k, df_aggr_, mat.theta.diff,
    lambda_, gamma_,   
    ...){
  
  "
  Lambda value obtained by CV (or other)
  
  # Example
  # lambda_=0.0005
  # gamma_=1
  "


  # -----------------------------------------------------------------------
  # Adaptive lasso penalization
  # -----------------------------------------------------------------------
  # ----- Penalization factor -----
  ## select column for substudy k; then remove distance between itself (k=k)
  theta.diff <- mat.theta.diff[,k]
  eta.list.pre <- theta.diff[-k]
  eta.list.pre[eta.list.pre==Inf] <- 999
  # If the MLE of the parameter is 0, drop that parameter from the adaptive lasso model
  include <- which(eta.list.pre!=0)
  eta.list <- eta.list.pre[include]
  penFactor <- 1 / (eta.list ^ gamma_)
  
  # ----- Lambda -----
  # [Kanapka:] glmnet rescales the penaltyFactor argument internally, so we will 
  # scale the lambda to counter this
  lambdaNew<- lambda_*sum(penFactor)/length(include)
  
  
  # -----------------------------------------------------------------------
  # Prepare dataset for regression using glmmLasso package
  # -----------------------------------------------------------------------
  
  # ----- etas: substudy indicators -----
  # Add the beta (here: etas) coefficients, indicators of substudy
  # these coefficients are added only when Intervenion==B (see Kanapka 2023)
  X.alphas.lasso <- data.frame(model.matrix(~ 0 + df_aggr_$substudy_id, data=df_aggr_))
  X.etas.lasso <- X.alphas.lasso[,-k] #* (as.numeric(factor(df_$Intervention))-1)
  
  
  # ----- Make X all together -----
  df_X <- as.data.frame(cbind(df_aggr_$means, X.etas.lasso))
  colnames(df_X) <- c("means", paste0("eta_", names(theta.diff)[-k]))
  
  # ----- Parameter estimation -----
  formula.glmmlasso <- as.formula(paste0(
    "means ~ 1 + ",
    paste(as.character(paste0("eta_", names(theta.diff)[-k])), collapse=" + ")
  ))
  
  
  # ----- fitting -----
  # [Kanapka:] glmnet requires at least 2 variables. To get around this, include a 
  # second dummy intercept. This dummy variable will always have a 
  # coefficient of zero. 
  
  if(length(include)==0){
    fit.glmmlasso.rnd <- glm(
      df_X$means ~ 1,
      family=gaussian
    )
  } else if(length(include)==1){
    fit.glmmlasso.rnd <- glmnet(
      cbind(1, df_X[,-1]),
      df_X$means, 
      family = "gaussian",
      intercept=T, 
      standardize=F, 
      lambda=lambdaNew, 
      penalty.factor = c(0,penFactor)
    )
  } else {
  fit.glmmlasso.rnd <- glmnet(
    df_X[-1], df_X$means, 
    family = "gaussian",
    intercept=T, 
    standardize=F, 
    lambda=lambdaNew, 
    penalty.factor = penFactor
    )
  }
  
  return(fit.glmmlasso.rnd)
  
}


# -----------------------------------------------------------------------------
# -- FIT 2 LIST (substudies) --
# -----------------------------------------------------------------------------
# Reads results, puts them in a list to save space :)
fit2list.adaptive.lasso <- function(fit_, i=i){
  list_k=list()
  
  # Values
  list_k[["mean"]] <- unlist(fit_$a0[[1]])
  list_k[["se"]] <- NA
  list_k[["lb_95"]] <- NA
  list_k[["ub_95"]] <- NA
  list_k[["prob_>0"]] = NA
  list_k[["n_sim"]] = i

  return(list_k)
}



