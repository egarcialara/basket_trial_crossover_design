
data {
  
  // data
  int<lower=1> N;  // number of: total rows (= total substudies)
  vector[N] Y;  // outcomes
  vector<lower=0>[N] se;   // known sampling error

  // priors
  int<lower=0> Intercept_mean;
  real<lower=0> Intercept_sd;
  int<lower=0> sd_V_nu;
  real<lower=0> sd_V_scale;
  int<lower=0> Intercept_nex_mean;
  real<lower=0> Intercept_nex_sd;

  // EXNEX
  array[N] real<lower=0, upper=1> pMix;

  

}
transformed data {
}
parameters {
  
  real Intercept; 
  real<lower=0> sd_V; 
  array[N] real mu; 
  
}
transformed parameters {
  // array[N] real<lower=0, upper=1>p_mix;
  // p_mix = pMix;

  // prior contributions to the log posterior
  real lprior = 0; 
  lprior += normal_lpdf(Intercept | Intercept_mean,Intercept_sd);
  lprior += normal_lpdf(sd_V | 0, sd_V_scale) - 1 * normal_lccdf(0 | 0, sd_V_scale);
  // lprior += student_t_lpdf(sd_V | sd_V_nu, 0, sd_V_scale) - 1 * student_t_lccdf(0 | sd_V_nu, 0, sd_V_scale);
 
  
}
model {
  
  for (k in 1:N) {
    
    target += log_mix(pMix[k],
        normal_lpdf(mu[k] | Intercept, sd_V),
        normal_lpdf(mu[k] | Intercept_nex_mean, Intercept_nex_sd)
    );
  }
 
  
  target += normal_lpdf(Y | mu, se);
   
  target += lprior;

}
generated quantities{

   // Update mixture proportions
  array[N] real<lower=0, upper=1> p_mix;
  for (k in 1:N) {
    real lp1 = bernoulli_lpmf(1 | pMix[k])
               + normal_lpdf(mu[k] | Intercept, sd_V);
    real lp2 = bernoulli_lpmf(0 | pMix[k])
               + normal_lpdf(mu[k] | Intercept_nex_mean, Intercept_nex_sd);
    p_mix[k] = exp(lp1 - log_sum_exp(lp1, lp2));
  }
  
}
