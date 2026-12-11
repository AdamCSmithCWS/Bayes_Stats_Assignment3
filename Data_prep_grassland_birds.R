library(sf)
library(tidyverse)
library(terra)
library(exactextractr)

grassland <- terra::rast("data/landcover_2022_consensus.tif")

## categories see "landcover_2022_consensus.lyrx"
grass_class <- data.frame(class = c(1:19),
                          landcover = c("Forest: Needleleaf",
                                        "Forest: Broadleaf",
                                        "Forest: Mixed",
                                        "Shrub",
                                        "Grass",
                                        "Pasture",
                                        "Crop",
                                        "Bare",
                                        "Developed",
                                        "Wetland",
                                        "Wet Forest: Needleleaf",
                                        "Wet Forest: Broadleaf",
                                        "Wet Forest: Mixed",
                                        "Wet Shrub",
                                        "Water",
                                        "Disturbed Grass (was crop)",
                                        "Disturbed Grass (was pasture)",
                                        "Forest: General",
                                        "Wet Forest: General"))

# re_class <- TRUE
# if(re_class){
grasses <- grassland
grasses[!grasses %in% c(5,6,16,17)] <- 0
grasses[grasses %in% c(5,6,16,17)] <- 1


crops <- grassland
crops[!crops %in% c(7)] <- 0
crops[crops %in% c(7)] <- 1

forests <- grassland
forests[!forests %in% c(1,2,3,11,12,13,18,19)] <- 0
forests[forests %in% c(1,2,3,11,12,13,18,19)] <- 1


dev <- grassland
dev[!dev %in% c(9)] <- 0
dev[dev %in% c(9)] <- 1

# saveRDS(grasses,"data/grasses.rds")
# saveRDS(crops,"data/crops.rds")
# saveRDS(forests,"data/forests.rds")
# saveRDS(dev,"data/dev.rds")
# }else{
#   grasses <- readRDS("data/grasses.rds")
#   crops <- readRDS("data/crops.rds")
#   forests <- readRDS("data/forests.rds")
#   dev <- readRDS("data/dev.rds") 
# }
# bbs <- read_sf("data/AllRoutes2024.shp") |> 
#   st_make_valid()


bbs <- readxl::read_xls("data/2026_currentStops.xls") |>
  mutate(x = round(POINT_X,3),
         y = round(POINT_Y,3),
         site = paste(Province,route,Stop,sep = "-")) |>  
  select(Province,route,Stop,site,
         x,y) |> 
  drop_na() |> 
  distinct()
  
bbs_n_unique_locations <- bbs |>
  mutate(route_name = paste0(Province,"-",route)) |> 
  group_by(route_name) |> 
  summarise(sd_x = sd(x),
            sd_y = sd(y),
            n_x = length(unique(x)),
            n_y = length(unique(y))) |> 
  rowwise() |> 
  mutate(sum_sd = sd_x + sd_y,
         max_n = max(n_x,n_y)) |> 
  filter(sum_sd > 0.09 & sum_sd < 1,
         max_n > 40)
  
dups <- bbs |> 
  group_by(Province,route,Stop,site) |> 
  summarise(n = n(),
            sdx = sd(x),
            sdy = sd(y)) |> 
  filter(n > 1)
  
bbs <- bbs |> 
  mutate(long = x,
         lat = y,
         route_name = paste0(Province,"-",route)) |>
  filter(!site %in% dups$site,
         route_name %in% bbs_n_unique_locations$route_name) |> 
  st_as_sf(coords = c("x","y"),
           crs = 4326) |> 
  st_transform(crs = bbsBayes2::equal_area_crs) |> 
  st_make_valid()



sask <- bbs |> 
  filter(Province == 79)


bbs_buff <- st_buffer(sask,250) |> 
  group_by(site) |> 
  summarise()
  

areab <- st_area(bbs_buff)

bbs_buff <- bbs_buff |> 
  mutate(area_ha = as.numeric(areab)/1e4) |> 
  st_transform(crs = st_crs(grassland))


bbs_grass <- exact_extract(x = grasses,
                           y = bbs_buff,
                           fun = "mean",
                           append_cols = c("site")) |> 
  rename(p_grassland = mean)

bbs_crops <- exact_extract(x = crops,
                           y = bbs_buff,
                           fun = "mean",
                           append_cols = c("site")) |> 
  rename(p_crops = mean)


bbs_dev <- exact_extract(x = dev,
                           y = bbs_buff,
                           fun = "mean",
                           append_cols = c("site")) |> 
  rename(p_dev = mean)

bbs_forests <- exact_extract(x = forests,
                         y = bbs_buff,
                         fun = "mean",
                         append_cols = c("site")) |> 
  rename(p_forest = mean)


stop_cover <- bbs_grass |> 
  left_join(bbs_crops,
            by = "site") |> 
  left_join(bbs_dev,
            by = "site") |> 
  left_join(bbs_forests,
            by = "site") |>
  rowwise() |> 
  mutate(test = sum(c_across(starts_with("p_"))))

sask <- sask |> 
  left_join(stop_cover,
            by = "site")


tst <- ggplot()+
  geom_sf(data = sask,
          aes(colour = p_grassland))+
  scale_colour_viridis_c()
tst

sask <- sask |> 
  filter(lat < 52) |> 
  select(route_name,Stop,site,
         long,lat,
         starts_with("p_")) |> 
  rename(stop = Stop)


show <- ggplot()+
  geom_sf(data = sask,
          aes(colour = p_grassland))+
  scale_colour_viridis_c()

show

sask_habitat <- sask |> 
  st_drop_geometry()

write_csv(sask_habitat,"grassland_habitat_bbs_survey_stops.csv")


library(bbsBayes2)

#fetch_bbs_data(level = "stop")

grassland_species <- data.frame(species = c("Chestnut-collared Longspur",
                                "Thick-billed Longspur",
                                "Lark Bunting",
                                "Brewer's Sparrow",
                                "Baird's Sparrow",
                                "Western Meadowlark",
                                "Bobolink",
                                "Savannah Sparrow",
                                "Upland Sandpiper",
                                "Grasshopper Sparrow"),
                                bird_guild = c(rep("grassland obligate",5),
                                               rep("grassland generalist",5)))


bbs_obs <- load_bbs_data(level = "stop")

surveys <- bbs_obs$routes |> 
  mutate(route_name = paste0(state_num,"-",route)) |> 
  filter(route_name %in% sask_habitat$route_name,
         year >= 2015,
         year <= 2025)
  

species <- bbs_obs$species |> 
  select(-species) |> 
  rename(species = english) |> 
  filter(species %in% grassland_species$species,
         unid_combined == TRUE) |> 
  select(aou,species)


surveys <- surveys |> 
  select(route_name,route_data_id,
         year) |> 
  expand_grid(species)

obs <- bbs_obs$birds |> 
  filter(route_data_id %in% surveys$route_data_id,
         aou %in% species$aou) |> 
  select(-c(country_num,
            state_num,
            route,rpid,year,
            bcr,unid_combined))

obs_func <- function(x){
  y <- x
  for(i in 1:length(x)){
    y[i] <- ifelse(x[i] == 0 | is.na(x[i]),0,1)
  }
  return(y)
}
long <- surveys |> 
  left_join(obs,
            by = c("route_data_id",
                   "aou")) |> 
  #drop_na() |> 
  mutate(across(.cols = starts_with("Stop_"),
                .fns = obs_func)) |> 
  pivot_longer(cols = starts_with("stop_"),
               values_to = "presence",
               names_prefix = "stop_",
               names_to = "stop")|> 
  select(-route_data_id) |> 
  mutate(stop = as.integer(stop)) |>
  filter(stop < 20)


wide <- long |> 
  select(-aou) |> 
  pivot_wider(id_cols = c(route_name,year,stop),
              values_from = presence,
    names_from = c(species),
              names_sep = "_") |> 
  rowwise() |> 
  mutate(stop = as.integer(stop),
         all_grassland_obligates = sum(c_across(`Chestnut-collared Longspur`:`Baird's Sparrow`)),
         all_grassland_obligates = ifelse(all_grassland_obligates > 0,1,0))



full <- wide |> 
  left_join(sask_habitat,
            by = c("route_name","stop"))


full_22 <- full |> #filter(year == 2022) |> 
  drop_na()

colSums(full_22[,c(4:9)])/nrow(full_22)





long_22 <- long|> 
  left_join(sask_habitat,
            by = c("route_name","stop")) |>
  drop_na() |> 
  select(-c(aou,))

long_22_t <- long_22 |> 
  left_join(grassland_species,
            by = "species") |> 
  rename(p_developed = p_dev) |> 
  select(species,
           year,
           route_name,
           stop,
           presence,
           p_grassland,
           p_crops,
           p_developed,
           p_forest,
           bird_guild)

write_csv(long_22_t,"Grasslands_and_birds.csv")

birds <- read_csv("Grasslands_and_birds.csv")


library(tidyverse)

demo <- birds |> 
  filter(species %in% c("Western Meadowlark",
                        "Baird's Sparrow",
                        "Chestnut-collared Longspur"))

vis <- ggplot()+
  geom_point(data = birds,
             aes(x = p_grassland,
                 y = presence),
             alpha = 0.05)+
  facet_wrap(vars(species), nrow = 5)+
  theme_bw()

vis

library(brms)

library(rethinking)


df <- long_22_t |> 
  filter(year == 2022) |> 
  mutate(species_i = as.integer(factor(species)))

m11.4_birds <- ulam(
  
  alist(
    
    presence ~ dbinom( 1 , p ) ,
    
    logit(p) <- a[species_i] + b[species_i]*p_grassland ,
    
    a[species_i] ~ dnorm( 0 , 1.5 ),
    
    b[species_i] ~ dnorm( 0 , 0.5 )
    
  ) , data=df , chains=4 , log_lik=TRUE )

precis( m11.4_birds , depth=2 )



m1 <- brm(presence ~ p_grassland + (p_grassland|species) + (1|route_name),
          data = long_22_t,
          family = bernoulli(),
          cores = 4,
          control = list(adapt_delta = 0.95))


summary(m1)

mean_route <- long_22_t |> 
  group_by(route_name) |> 
  summarise(mean_grass = mean(p_grassland)) |> 
  arrange(mean_grass)

median_route <- unlist(unname(mean_route[floor(nrow(mean_route)/2),"route_name"]))

p_grass_prediction <- data.frame(p_grassland = seq(from = min(long_22_t$p_grassland),
                                                   to = max(long_22_t$p_grassland),
                                                   length.out = 30))

new_df <- long_22_t |> 
  filter(route_name == median_route) |> 
  select(species,route_name) |> 
  distinct() |> 
  expand_grid(p_grass_prediction)



preds <- posterior_epred(m1,newdata = new_df) |> 
  t() |> 
  as_tibble()

new_dfp <- bind_cols(new_df,preds) |> 
  pivot_longer(values_to = "predicted",
               cols = starts_with("V"),
               names_to = "iter")

predicted <- new_dfp |> 
  group_by(species,route_name,p_grassland) |> 
  summarise(mean = mean(predicted),
            median = median(predicted),
            q5 = quantile(predicted,0.05),
            q95 = quantile(predicted,0.95),
            .groups = "drop")

show <- ggplot(data = predicted,
               aes(x = p_grassland,
                   y = mean))+
  geom_ribbon(aes(ymin = q5,ymax = q95,
                  fill = species),
              alpha = 0.1)+
  geom_line(aes(colour = species))

show





