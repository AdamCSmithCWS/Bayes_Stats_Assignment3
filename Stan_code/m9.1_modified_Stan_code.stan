
data{
    int<lower=1> N; // number of observations
    int<lower=1> n_cid; // number of continent groups
    vector[N] log_gdp_std; // the response variable: log GDP, scaled by its mean
    vector[N] rugged_std; // the predictor: ruggedness, scaled by its maximum
    array[N] int<lower=1, upper=n_cid> cid; // the indicator for continent (1 = Africa, 2 = not Africa)
}

transformed data{
    real rugged_bar = mean(rugged_std); // replaces the hard-coded 0.215
}

parameters{
    vector[n_cid] a; // intercepts (log GDP at average ruggedness)
    vector[n_cid] b; // slopes
    real<lower=0> sigma; // sd of observations around mu
}

model{
    vector[N] mu; // local to the model block
    a ~ normal( 1 , 0.1 );
    b ~ normal( 0 , 0.3 );
    sigma ~ exponential( 1 );
    for ( i in 1:N ) {
        mu[i] = a[cid[i]] + b[cid[i]] * ( rugged_std[i] - rugged_bar );
    }
    log_gdp_std ~ normal( mu , sigma );
}

generated quantities{
    vector[N] mu; // re-declared here, so it is saved in the output
    vector[N] log_lik; // pointwise log-likelihood
    array[N] real y_rep; // posterior predictive draws
    real b_diff = b[1] - b[2]; // slope difference: Africa minus not Africa
    for ( i in 1:N ) {
        mu[i] = a[cid[i]] + b[cid[i]] * ( rugged_std[i] - rugged_bar );
        log_lik[i] = normal_lpdf( log_gdp_std[i] | mu[i] , sigma );
        y_rep[i] = normal_rng( mu[i] , sigma );
    }
}
