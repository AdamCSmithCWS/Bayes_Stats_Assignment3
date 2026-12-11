library(tidyverse)
library(cmdstanr)
library(shinystan)


## model that works on the count of number of TRES banded each day
## first must summarise the dataset so that it has one row for every day
## and columns for number of banded TRES, year, day_season (1 through last day of longest season)

dt <- read_tsv("data/cmmn-det-lpbo_naturecounts_data.txt") ## the readme file with the data download suggested this was a csv file, 
#days_monitored <- read_tsv("data/cmmn-det-lpbo_naturecounts_data.txt") ## the readme file with the data download suggested this was a csv file, 

#dt <- days_monitored
species <- "Tree Swallow"

species_latin <- naturecounts::search_species(species) |> 
  filter(english_name == species) |> 
  select(scientific_name) |> 
  unlist() |> 
  unname()

first_year <- 1990 # setting a first year to consider
last_year <- 2024 # last year to consider
n_years <- length(c(first_year:last_year)) # number of years to consider

dt_sel <- dt |> 
  filter(ScientificName == species_latin,
         MonthCollected %in% c(4:6),#spring migration - April through June
         YearCollected >= first_year,
         YearCollected <= last_year) # only 1990 onwards

dt_days_with_banding <- dt |> 
  filter(MonthCollected %in% c(4:6),#spring migration - April through June
         YearCollected >= first_year,
         YearCollected <= last_year) |>  # only 1990 onwards 
  mutate(year = (YearCollected-first_year)+1, # years as 1:most recent year
         doy = JulianDay) |> 
  group_by(year,doy) |> 
  summarise(n_obs = n())


# dt_days_with_banding_alt <- days_monitored |> 
#   filter(MonthCollected %in% c(4:6),#spring migration - April through June
#          YearCollected >= first_year,
#          YearCollected <= last_year) |>  # only 1990 onwards 
#   mutate(year = (YearCollected-first_year)+1, # years as 1:most recent year
#          doy = JulianDay) |> 
#   group_by(year,doy) |> 
#   summarise(n_obs = n())


sp_obs <- dt_sel |> 
  mutate(year = (YearCollected-first_year)+1, # years as 1:most recent year
         doy = JulianDay) |> 
  group_by(year,doy) |> 
  summarise(bands = sum(ObservationCount3)) |> # census count
  ungroup()

sp_obs <- sp_obs |> 
  full_join(dt_days_with_banding,
            by = c("year","doy")) |> 
  mutate(bands = ifelse(is.na(bands),
                                   0,
                        bands))

first_doy <- min(sp_obs$doy)

sp_obs <- sp_obs |> 
  mutate(day_season = doy-(first_doy-1))

n_days = nrow(sp_obs)
n_day_season = max(sp_obs$day_season)

###
### fake climate data
fake_nao <- rnorm(n_years)


## simulated data
sd_season <- 1#~ exponential(5);// prior for the standard deviaiton using the exponential distribution
beta_climate <- -0.5 #~ normal(0,1);
alpha <- 3 #~ student_t(3,4,1);
season <- rnorm(max(sp_obs$day_season))# ~ normal(0,1);
sdnoise <- 0.5 #~ normal(0,1);
 sim_func <- function(day_season,year){
   count <- vector(length = length(day_season))
   for(i in 1:length(day_season)){
     e <- exp(alpha + season[day_season[i]]+ beta_climate*fake_nao[year[i]])
     count[i] <- rnbinom(1,mu = e,size = 1/sqrt(sdnoise))
   }
   return(count)
 }
sim_count <- sp_obs |> 
  mutate(count_sim = sim_func(day_season,year))


### need to fill in a data list with these names objects
stan_data <- list(n_days = n_days,
                  n_years = n_years,
                  n_day_season = n_day_season,
                  use_likelihood = 1, # 0 = prior prediction, set to 1 if fitting model
                  bands = sim_count$count_sim,
                  year = sp_obs$year,
                  day_season = sp_obs$day_season,
                  climate = fake_nao)

mod1 <- cmdstanr::cmdstan_model("stan_code/model_TRES.stan")

stan_fit <- mod1$sample(data = stan_data,
                        parallel_chains = 4)




stan_summary <- stan_fit$summary()


## comparing true with fitted values

to_plot <- stan_summary |> 
  filter(variable %in% c("sd_season",
                         "beta_climate",
                         "alpha",
                         "sdnoise"))

truth <- data.frame(variable = c("sd_season",
                                 "beta_climate",
                                 "alpha",
                                 "sdnoise"),
                    mean = c(sd_season,
                             beta_climate,
                             alpha,
                             sdnoise))


comparison_plot <- ggplot(data = to_plot,
                          aes(x = variable,
                              y = mean))+
  geom_pointrange(aes(ymin = q5,
                      ymax = q95))+
  geom_point(data = truth, colour = "red")

comparison_plot


# launch_shinystan(stan_fit)

# library(shinystan)
# 
# launch_shinystan(stan_fit)

key_params <- stan_summary |> 
  filter(variable %in% c("phi","sd_season","alpha","beta_climate",
                         "season[1]"))

mean_predicted_counts <- stan_summary |> 
  filter(grepl("bands_sim",variable))


hist(mean_predicted_counts$mean)
hist(mean_predicted_counts$q95)

hist(stan_data$bands)




# posterior predictive checks ---------------------------------------------


library(bayesplot)
library(posterior)

pred <- stan_fit$draws(variable = "bands_sim",format = "draws_matrix")


obs <- sp_obs$bands


color_scheme_set("brightblue")
ppc_dens_overlay(obs, pred[1:50, ])

prop_zero <- function(x) mean(x == 0)
u95 <- function(x) quantile(x,p = 0.95)
ppc_stat(obs, pred, stat = "u95")

u95(obs)

