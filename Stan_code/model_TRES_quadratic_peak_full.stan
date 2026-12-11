// phase-shift peak migration model
// assumes that the migration peak is approximately a quadratic curve


data {
  int<lower=1> n_days;
  int<lower=1> n_day_season;
  array[n_days] int<lower=0> count;
  vector[n_days] day_season;
  vector[n_days] climate;              // centered to mean zero
  vector[n_day_season] day_season_pred;
  vector[n_days] year_centered; // centered year value, centered on the mid-year of the time series
  // int<lower=0> n_years; //  number of years
  // int<lower=0> n_day_season; //  number of days in the year (season)
  int<lower=0,upper=1> use_likelihood; // if set to 0, then generates predictions from the priors
  
}

parameters {
  real alpha;                     // peak abundance / value
  real<upper=0> beta2;            // curvature — constrained negative for a hump
  real<lower=0> mu_peak;                   // mean peak day_season cannot be negative because no negative days
  real beta_climate;                     // shift in doys per unit climate index
  real<lower=0> sigma;
  real beta_year; // simple linear effect of year.

}

transformed parameters {

  vector[n_days] mu = alpha + beta2 * square(day_season - (mu_peak + beta_climate * climate + beta_year*year_centered));
  real<lower=0> phi;
  
    phi = 1/sqrt(sigma); //as recommended to avoid prior that places most prior mass at very high overdispersion by https://github.com/stan-dev/stan/wiki/Prior-Choice-Recommendations

//   // Alternative for future consideration would be to model an asymetrical curve
// mu[i] = alpha * exp(-0.5 * square((day_season[i] - peak[i]) / sigma_curve[i]))
//       * (1 + erf(skew * (day_season[i] - peak[i]) / sigma_curve[i]));

      
}

model {
  // Priors
  alpha    ~ student_t(3,4,1);
  beta2    ~ normal(-0.01, 0.05); // weakly informative: moderate width hump
  mu_peak  ~ normal(5, 5);     // prior peak around late April / early May
  beta_climate  ~ normal(0, 1);
  beta_year  ~ normal(0, 1);
  sigma    ~ normal(0,1);

if(use_likelihood){ // only uses the observed counts (bands) if use_likelihood == 1
  // likelihood poisson distributed counts with a log-link 
  // bands ~ poisson_log(E); // E is the vector that represents the sum of each parameter for every data point
  count ~ neg_binomial_2_log(mu,phi); // E is the vector that represents the sum of each parameter for every data point
  }
 

}

generated quantities {
  vector[n_days] log_lik;
  array[n_days] int<lower=0> count_sim;
  
  vector[n_day_season] predicted_high_climate; // predicted values based only on climate, holding year steady at the mid-ear (2007)
  vector[n_day_season] predicted_low_climate;

  vector[n_day_season] predicted_1990;
  vector[n_day_season] predicted_2024;
  
  
  // simulated values of bands based on the estimated parameters
  // these bands_sim provide prior predictions if use_likelihood == 0 and posterior predictions if use_likelihood == 1
  // bands_sim = poisson_log_rng(E); // generates poisson distributed values with mean = E
  for(i in 1:n_days){
    count_sim[i] = neg_binomial_2_log_rng(mu[i],phi); // generates poisson distributed values with mean = E
  log_lik[i] = neg_binomial_2_log_lpmf(count[i] | mu[i],phi);
  }
  
  for(i in 1:n_day_season){
    predicted_high_climate[i] = exp(alpha + beta2 * square(day_season_pred[i] - mu_peak + beta_climate * 1));
    predicted_low_climate[i] = exp(alpha + beta2 * square(day_season_pred[i] - mu_peak + beta_climate * (-1)));

    predicted_1990[i] = exp(alpha + beta2 * square(day_season_pred[i] - mu_peak + beta_year * (-17)));
    predicted_2024[i] = exp(alpha + beta2 * square(day_season_pred[i] - mu_peak + beta_year * (17)));
  
  }
  
  
}

