
data{
    int<lower=1> N; // number of observations
    int<lower=1> n_groups; // number of groups
    vector[N] y; // the response variable
    vector[N] x; // the predictor
    array[N] int<lower=1, upper=n_groups> group_id; // the indicator for group
}

transformed data{
    real x_bar = mean(x);
}

parameters{
     vector[n_groups] a_raw; // uncentered parameterisation
     real a_bar; // population mean of the group intercepts
     real<lower=0> sigma_a; // sd of group intercepts
     real b; // slope, shared by all groups
     real<lower=0> sigma; // sd of observations around mu
}

// including a transformed parameters block to account for
// the uncentered parameterisation
transformed parameters {
  vector[n_groups] a; // group intercepts

  a = a_bar + sigma_a * a_raw;
  // vectorized re-scaling and centering of a_raw
  // equivalent to a ~ normal(a_bar, sigma_a);
}

model{
    vector[N] mu;
    a_bar ~ normal( 1 , 0.1 );
    a_raw ~ std_normal(); // same as writing normal(0,1)
    sigma_a ~ exponential( 1 );
    b ~ normal( 0 , 0.3 );
    sigma ~ exponential( 1 );

    for ( i in 1:N ) {
        mu[i] = a[group_id[i]] + b * ( x[i] - x_bar );
    }
    y ~ normal( mu , sigma );
}

generated quantities{
    vector[N] log_lik;
    array[N] real y_rep;
    for ( i in 1:N ) {
        real mu_i = a[group_id[i]] + b * ( x[i] - x_bar ); // local to the loop
        log_lik[i] = normal_lpdf( y[i] | mu_i , sigma );
        y_rep[i] = normal_rng( mu_i , sigma );
    }
}
