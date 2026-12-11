
// DAG representation of Tree Swallow Banding counts per day


// The input data 
data {
  int<lower=0> n_days; //  number days
  int<lower=0> n_years; //  number of years
  int<lower=0> n_day_season; //  number of days in the year (season)
  int<lower=0,upper=1> use_likelihood; // if set to 0, then generates predictions from the priors
  
  
  array[n_days] int<lower=0> bands; // counts of the number of banded birds each day
  array[n_days] int<lower=1,upper=n_years> year; // year value (1 through n_years)
  array[n_days] int<lower=1,upper=n_day_season> day_season; // day of year value (1 through n_day_season)
  
  vector[n_years] climate;
}

// 
parameters {
  
  real beta_climate;
  real alpha;
  sum_to_zero_vector[n_day_season] season; //special kind of vector that enforces a sum-to-zero contraint  
  real<lower=0> sd_season; // stnadard deviation of the season parameters (random effect)
  real<lower=0> sdnoise; //negative binomial dispersion term
}


// this is a new (optional) section that allows for summing and combining parameters
// often used to simplify the use of loops.
transformed parameters {
  vector[n_days] E; // log-scale likelihood
  vector[n_day_season] season_scale; //transformation of the season values, trick for better convergence
  real<lower=0> phi;
       
       
  phi = 1/sqrt(sdnoise); //as recommended to avoid prior that places most prior mass at very high overdispersion by https://github.com/stan-dev/stan/wiki/Prior-Choice-Recommendations

  season_scale = sd_season * season;
  
  for(i in 1:n_days){
    E[i] = beta_climate*climate[year[i]] + //this is the climate value indexed to the year associated with the count
    alpha + // overall intercept
    season_scale[day_season[i]] //intercept for each day of the year
    ;
  }
  
}


// 
model {

if(use_likelihood){ // only uses the observed counts (bands) if use_likelihood == 1
  // likelihood poisson distributed counts with a log-link 
  // bands ~ poisson_log(E); // E is the vector that represents the sum of each parameter for every data point
  bands ~ neg_binomial_2_log(E,phi); // E is the vector that represents the sum of each parameter for every data point
  }
  
  //priors
  sd_season ~ exponential(5);// prior for the standard deviaiton using the exponential distribution
  beta_climate ~ normal(0,1);
  alpha ~ student_t(3,4,1);
  season ~ normal(0,1);
  sdnoise ~ normal(0,1);

}

// optional (but very useful) section that performs summaries of parameters etc.
generated quantities {
  array[n_days] int<lower=0> bands_sim;
  // simulated values of bands based on the estimated parameters
  // these bands_sim provide prior predictions if use_likelihood == 0 and posterior predictions if use_likelihood == 1
  // bands_sim = poisson_log_rng(E); // generates poisson distributed values with mean = E
  bands_sim = neg_binomial_2_log_rng(E,phi); // generates poisson distributed values with mean = E
}
