
# -------------------------
# Run EXAMPLE
# --------------------------
  # nsim = 500
  # K = 60  (nr. substudies in basket trial)
  # mu = 0.3  (true overall mean)
  # tau = 0.2  (true between-substudy heterogeneity)
  # sds = seq(0.001, 0.5, length.out=20)  (within-substudy variance)


data.gen.complete.exchangeability <- function(K, mu, sds, tau, nsim){
  "
  K: number of substudies
  mu: true overall effect
  sds: sigma_k; standard deviation for observations within substudy
  tau: sigma_EX: variation for true effects of substudies from true overall effect
  nsim: number of simulations
  "

  # Draw true theta_k
  # [k=1 1,...,NSIM;  k=2 1,...,NSIM;  k=...,K]
  set.seed(123)
  theta.true = rnorm(n=nsim*K, mean=mu, sd=tau)
  

  # Draw observed theta_k (one row per sd_k)
  theta.observed.mat <- list()
  for(i in c(1:length(sds))){
    sd_ = sds[[i]]
    theta.observed.mat[[i]] <- rnorm(n=nsim*K, mean=theta.true, sd=sd_)
  }


  return(list(theta.observed.mat=theta.observed.mat, theta.true=theta.true))
  

}

