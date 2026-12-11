library(tidyverse)
library(cmdstanr)
library(shinystan)
library(mgcv)
library(naturecounts)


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



sp_obs <- dt_sel |> 
  mutate(year = (YearCollected-first_year)+1, # years as 1:most recent year
         doy = JulianDay) |> 
  group_by(year,doy) |> 
  summarise(count = sum(ObservationCount3),
            .groups = "drop") |>  # census count
  drop_na()




mid_doy <- median(sp_obs$doy)
mid_year <- median(c(min(sp_obs$year):max(sp_obs$year)))

sp_obs <- sp_obs |> 
  mutate(day_season = doy-(mid_doy),
         year_centered = year-mid_year)

# nao <- read.fwf(file = "https://www.cpc.ncep.noaa.gov/products/precip/CWlink/pna/norm.nao.monthly.b5001.current.ascii.table",
#                   header = FALSE,
#                 skip = 1,
#                 widths = c(5, rep(7,12)),
#                 strip.white = TRUE,
#                 col.names = c("year",month.name)) # accessed on September 18, 2023
# saveRDS(nao,file = "data/nao.rds")

nao <- readRDS("data/nao.rds")
###
### fake climate data
real_nao <- data.frame(YEAR = first_year:last_year,
                       year = 1:n_years) |> 
  left_join(nao,
            by = c("YEAR" = "year")) |> 
  rowwise() |> 
  mutate(climate = mean(January:May)) |> 
  select(year,climate)

sp_obs <- sp_obs |> 
  left_join(real_nao,
            by = "year") 


day_season_pred <- c(min(sp_obs$day_season):max(sp_obs$day_season))

n_day_season <- length(day_season_pred)

N = nrow(sp_obs)

# setting up the seasonal quadratic peak phase-shift model ---------------------------------------------


alt_stan_model <- "stan_code/model_TRES_quadratic_peak_full.stan"


stan_data <- list(n_days = N,
                  count = sp_obs$count,
                  day_season = sp_obs$day_season,
                  climate = sp_obs$climate,
                  n_day_season = n_day_season,
                  day_season_pred = day_season_pred,
                  year_centered = sp_obs$year_centered,
                  use_likelihood = 1)


mod1 <- cmdstanr::cmdstan_model(alt_stan_model)

stan_fit <- mod1$sample(data = stan_data,
                        parallel_chains = 4)




stan_summary <- stan_fit$summary()

preds_high <- stan_summary |> 
  filter(grepl("predicted_high",variable)) |> 
  mutate(climate = "high",
         doy = 1:stan_data$n_day_season)
preds_low <- stan_summary |> 
  filter(grepl("predicted_low",variable)) |> 
  mutate(climate = "low",
         doy = 1:stan_data$n_day_season)

preds_plot <- preds_high |> 
  bind_rows(preds_low)


doy_summary <- sp_obs |> 
  group_by(day_season) |> 
  summarise(mean = mean(count),
            .groups = "drop") |> 
  mutate(doy = day_season - min(day_season))


tst <- ggplot(data = preds_plot,
              aes(x = doy,
                  y = mean))+
  geom_ribbon(aes(ymin = q5,
                  ymax = q95,
                  fill = climate),
              alpha = 0.3)+
  geom_line(aes(colour = climate))+
  geom_point(data = doy_summary)

tst



preds_1990 <- stan_summary |> 
  filter(grepl("predicted_1990",variable)) |> 
  mutate(year = "1990",
         doy = 1:stan_data$n_day_season)
preds_2024 <- stan_summary |> 
  filter(grepl("predicted_2024",variable)) |> 
  mutate(year = "2024",
         doy = 1:stan_data$n_day_season)

preds_year <- preds_1990 |> 
  bind_rows(preds_2024)


tst2 <- ggplot(data = preds_year,
              aes(x = doy,
                  y = mean))+
  geom_ribbon(aes(ymin = q5,
                  ymax = q95,
                  fill = year),
              alpha = 0.3)+
  geom_line(aes(colour = year))+
  geom_point(data = doy_summary)

tst2


stan_summary |> filter(grepl("beta",variable))
# posterior predictive checks ---------------------------------------------


library(bayesplot)
library(posterior)

pred <- stan_fit$draws(variable = "count_sim",format = "draws_matrix")


obs <- sp_obs$count


color_scheme_set("brightblue")
ppc_dens_overlay(obs, pred[1:50, ])

prop_zero <- function(x) mean(x == 0)
u95 <- function(x) quantile(x,p = 0.95)
ppc_stat(obs, pred, stat = "u95")

u95(obs)

