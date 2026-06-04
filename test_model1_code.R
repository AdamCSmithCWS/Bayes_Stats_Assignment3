library(tidyverse)
library(cmdstanr)

N <- 100

y <- rnorm(N,2,0.9)

stan_data <- list(N = N,
                  y = y)

mod1 <- cmdstanr::cmdstan_model("stan_code/model_test1.stan")

stan_fit <- mod1$sample(data = stan_data,
                        parallel_chains = 4)

?cmdstanr::sample


stan_summary <- stan_fit$summary()


