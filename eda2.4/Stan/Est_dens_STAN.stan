////////////////////////////////////////////////////////////////////////////////
////////////////////////////////////////////////////////////////////////////////
//                             Est_dens_STAN                                  //
//////////////////////////////////////////////////////////////////////////////// 
//
// This Stan program defines the model introduced by 
// Wyatt et al. 2003 Can J Fish Aq Sci. Here we use it 
// to estimate fish abundance and densities from electrofishing data
//
// @ Torbjörn Säterberg(torbjorn.saterberg@slu.se) 240506
//
//
// 
// data {
//   int<lower=0> M;                          // Number of sites
//   int<lower=1> max_Ki;                     // maximum number of electro fishing operations across all sites  
//   array[M] int<lower=1, upper=max_Ki> Ki;  // Number of passes per site
//   array[M] real<lower=0> a;                // Area of each sampling site
//   matrix[M, max_Ki] cij;                   // Number of fish caught per pass
//   
// }
// 
// parameters {
//   real mu_p;                 // Mean of logit-transformed capture probability
//   real<lower=0> sigma_p;     // Standard deviation of logit-transformed capture probability
//   real mu_d;                 // Mean of log-transformed population density
//   real<lower=0> sigma_d;     // Standard deviation of log-transformed population density
//   array[M] real<lower=0> di;       // Log-transformed population density at each site
//   array[M, max_Ki + 1] real <lower=0> ni;  // Number of fish remaining after each pass at each site
//   array[M] real<lower=0> pi;       // Capture probability at each site
// }
// 
// 
// model {
//   // Priors
//   mu_p ~ normal(0, 1);
//   sigma_p ~ cauchy(0, 2.5);
//   mu_d ~ normal(0, 10);
//   sigma_d ~ cauchy(0, 2.5);
//   
//   // Likelihood
//   for (i in 1:M) {
//     di[i] ~ normal(mu_d, sigma_d); // Population density
//     pi[i] ~ normal(mu_p, sigma_p); // Calculate capture probability
//     ni[i,1] ~ poisson(exp(di[i] + log(a[i])));          // Population size before first pass
// 
// 
//  
//     for (j in 1:Ki[i]) {
//       cij[i,j] ~ binomial_logit(ni[i,j], pi[i]); // Fish caught
//       ni[i,j+1] = ni[i,j] - cij[i,j];          // Number of fish remaining
//     }
//   }
// }

data {
  int<lower=1> M;           // Number of sites
  array [M] int<lower=1> K;        // Number of passes at each site
  array [M] real<lower=0> a;       // area of each site
  array [M, max(K)] int<lower=0> c; // Number of captures on each pass at each site
}

parameters {
  real<lower=0> mu_p;       // Mean of the logistic transformation of capture probability
  real<lower=0> sigma_p;    // Standard deviation of the logistic transformation of capture probability
  real<lower=0> mu_d;       // Mean of log population density
  real<lower=0> sigma_d;    // Standard deviation of log population density
  array [M] real<lower=0> logit_p; // Logistic transformation of capture probability for each site
  array [M] real<lower=0> log_d;   // Log population density for each site
}

transformed parameters {
  array [M] real<lower=0, upper=1> p;  // Capture probability for each site
  array [M] real<lower=0> d;           // Population density for each site

  for (i in 1:M) {
    p[i] = inv_logit(logit_p[i]);  // Inverse logit transformation
    d[i] = exp(log_d[i]);           // Exponential transformation
  }
}

model {
  // Priors for between-site variation
  mu_p ~ normal(0, 10);        // Adjust scale as needed
  sigma_p ~ normal(0, 10);     // Adjust scale as needed
  mu_d ~ normal(0, 10);        // Adjust scale as needed
  sigma_d ~ normal(0, 10);     // Adjust scale as needed

  // Priors for within-site variation
  logit_p ~ normal(mu_p, sigma_p); // Logistic transformation of capture probability
  log_d ~ normal(mu_d, sigma_d);   // Log population density

  // Likelihood
  for (i in 1:M) {
    // Population size before the first pass
    int n1;
    n1 ~ poisson(a[i] * d[i]); //<lower=0>

    // Likelihood of the captures on each pass
    for (j in 1:K[i]) {
      target += binomial_lpmf(c[i, j] | n1, p[i]);
    }
  }
}
