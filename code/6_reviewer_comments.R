########################################
# Purpose: Reviewer comments           #
# Author: Henrik-Alexander schubert    #
# E-mail: schubert@demogr.mpg.de       #
# Date: 06.02.2026                     #
########################################

rm(list = ls())

options(scipen=999)

library(data.table)
library(tidyverse)
library(sf)
library(usmap)
library(lme4)
library(patchwork)
library(texreg)

# Load the graphics package
source("functions/Graphics.R")

# Load the fertility data
source("functions/paths.R")


## Functions ===================================================================

recode_spanish_provinces <- function(old){
  new <- old
  new[new=="Ciudad Autónoma de Melilla"] <- 'Ciudad Autonoma de Melilla'
  new[new=="Andalucía"] <- 'Andalucia'
  new[new=='Canarias'] <- 'Canarias'
  new[new=='Castilla-La Mancha'] <- 'Castilla-la Mancha'
  new[new=="Cataluña"] <- 'Cataluna'
  new[new=='Galicia'] <- 'Galicia'
  new[new=='La Rioja'] <- 'La Rioja'
  new[new=='Illes Balears'] <- 'Illes Balears'
  new[new=="País Vasco"] <- 'Pais Vasco'
  new[new=="Castilla y León"] <- 'Castilla y Leon'
  new[new=='Extremadura'] <- 'Extremadura'
  new[new=="Ciudad Autónoma de Ceuta"] <- 'Ciudad Autonoma de Ceuta'
  new[new=='Comunidad Foral de Navarra'] <- 'Comunidad Foral de Navarra'
  new[new=="Aragón"] <- 'Aragon'
  new[new=='Comunitat Valenciana'] <- 'Comunidad Valenciana'
  new[new=="Territorio no asociado a ninguna autonomía"] <- ''
  new[new=='Comunidad de Madrid'] <- 'Comunidad de Madrid'
  new[new=='Cantabria'] <- 'Cantabria'
  new[new=='Principado de Asturias'] <- 'Principado de Asturias'
  new[new=="Región de Murcia"] <- 'Region de Murcia'
  
  return(new)
}


# Load the fertility data for the subnational units
lapply(paths_countries, function(path) {
  if (str_detect(path, ".csv")) {
    fert_fin <- read.csv(paths_countries$path_fin,
                         encoding = "latin1")
  } else {
    load(path, envir = .GlobalEnv)
  }
})

# Reviewer 1 ===================================================================

## Reviewer 1. Comment 3 -------------------------------------------------------


## compute SE for # of births
compute_SE <- function(DataValue, N.sim, LocID, Year) {
  ## Poisson dist for birth occurence (ref as below) - like for B3 ASFR
  # Gam CM, Tanniou J, Keiding N, Lokkegaard EL.
  # A model for the distribution of daily number
  # of births in obstetric clinics based on a
  # descriptive retrospective study. BMJ open. 2013 Aug 1;3(8).
  
  ## set seed for replication using keys by converting first into string
  set.seed(char2seed(paste(LocID, Year, sep="-"),set=FALSE))
  sim.birth <- rpois(N.sim, DataValue)
  StandardErrorValue <- sd(sim.birth)
  output <- data.table(Mean=DataValue, SE=StandardErrorValue)
  return(output)	  
}


## Simulate the impact of
# a) stochasticity using a Poisson distribution
# b) the impact of population size

# Simulate for different sizes
N <- c(5000, 10000, 20000, 30000, 50000)

# Set the number of simulation runs
n_sim <- 1000

# Set the seed
set.seed(1789)

### 1. Estimate the population share for men and women -------------------------

# Make the data to data.table
asfr <- as.data.table(asfr_us)

# Estimate the population share
asfr <- asfr[, .(age = age,
            asfr_female = asfr_female,
            asfr_male = asfr_male,
            share_men = pop_male / sum(pop_male),
           share_women = pop_female / sum(pop_female)),
        by = .(state, year)]

### 2. Simulate the results ----------------------------------------------------

# Function to simulate the data for different population sizes

## Input:
# nx_adj : the reweighted exposures (nx_adj = (nx / sum(nx)) * N)
# fx : fx -> the age-specific fertility rate
# n_sim: the number of simulations (i.e. 1000)
# expos_size: the size of the population

simulate_randomness <- function(nx_adj, fx, n_sim, expos_size) {
  
  # Create a container
  results <- expand.grid(pop_size = expos_size,
                         sim = 1:n_sim, 
                         TFR = NA)
  
  # Re-weighting of exposure size following Schmertmann (2021)
  nx_adj <- nx_adj * expos_size

  # Run the simulations
  for (i in 1:n_sim) {
    
    # Simulate the male events
    births <- rpois(n = length(nx_adj), lambda = fx * nx_adj)
    
    # Estimate the TFR
    results$TFR[i] <- sum(births / nx_adj)
  }
  
  return(results$TFR)
  
}

# Make a test run
test_df <- asfr[state == "Alaska" & year == 2004, ]
test_res <- simulate_randomness(nx_adj = test_df$share_men,
                    fx = test_df$asfr_male,
                    n_sim = 1000,
                    expos_size = 2000)
hist(test_res)

# Estimate the two-sex TFR
asfr[, tfr2 := 0.5 * (sum(asfr_female) + sum(asfr_male)), by = .(state, year)]

# Reweighted TFR
asfr[, asfr_count_m := (asfr_male / sum(asfr_male)) * tfr2, by = .(state, year)]
asfr[, asfr_count_f := (asfr_female / sum(asfr_female)) * tfr2, by = .(state, year)]

# Simulate for men and women for all states and years --------------------------

# Create a container
container_sim <- vector("list", length = length(N))
names(container_sim) <- N

# Simulate the data
for (n in seq_along(N)) {
  
  cat("N: ", n, "\n")
  
  tmp <- asfr[, .(sim_tfr_men = simulate_randomness(nx_adj = share_men, fx = asfr_count_m, n_sim = 1000, expos_size= N[n]),
              sim_tfr_women = simulate_randomness(nx_adj = share_women, fx = asfr_count_f, n_sim = 1000, expos_size= N[n])), by = .(state, year)]
  
  # Assign the result
  container_sim[[n]] <- tmp
  rm(tmp)
}

## Analyze the simulation results ----------------------------------------------

# Bind the results together
container_sim <- rbindlist(container_sim, idcol="N")

# Estimate the TFR ratios
container_sim[, tfr_ratio := sim_tfr_men / sim_tfr_women]

# Make N to a numeric variable
container_sim[, N:= as.numeric(N)]

# Create the summary data
sim_res_summary <- container_sim[, .(median = median(tfr_ratio),
                  lower_80 = quantile(tfr_ratio, prob=(1-0.8)/2),
                  lower_90 = quantile(tfr_ratio, prob=(1-0.9)/2),
                  min = min(tfr_ratio),
                  upper_80 = quantile(tfr_ratio, prob=1-(1-0.8)/2),
                  upper_90 = quantile(tfr_ratio, prob=1-(1-0.9)/2),
                  max = max(tfr_ratio)),
              by = .(state, year, N)]


# Plot the simulation restuls
dodge <- 1
ggplot(data = subset(sim_res_summary, year==2004), aes(x = fct_reorder(state, median), group = factor(N), colour = factor(N))) +
  geom_hline(yintercept = 1) +
  geom_point(aes(y=median), position=position_dodge(width=dodge)) +
  geom_linerange(aes(ymin=lower_80, ymax=upper_80, linewidth = "80%-quantiles"), position=position_dodge(width=dodge)) +
  geom_linerange(aes(ymin=lower_90, ymax=upper_90, linewidth = "90%-quantiles"), position=position_dodge(width=dodge)) +
  geom_errorbar(aes(ymin=min, ymax=max, linewidth = "Min-Max"), position=position_dodge()) +
  scale_linewidth_manual("", values = c(1.5, 1, 0.1)) +
  scale_y_log10("TFR ratio (Simulated)", n.breaks = 10) +
  scale_colour_viridis_d("N:") +
  coord_flip() +
  theme(
    axis.title.y = element_blank(),
    legend.byrow = T
  )
ggsave(filename = "figures/simulation_tfr_ratio.pdf", height=25, width=20, unit="cm")


# Sample observations
sample_obs <- container_sim[sample(1:nrow(container_sim), size = 2000, replace=F), ]

dodge <- 0
container_sim[, .(median = median(tfr_ratio),
                  lower_80 = quantile(tfr_ratio, prob=(1-0.8)/2),
                  lower_90 = quantile(tfr_ratio, prob=(1-0.9)/2),
                  min = min(tfr_ratio),
                  upper_80 = quantile(tfr_ratio, prob=1-(1-0.8)/2),
                  upper_90 = quantile(tfr_ratio, prob=1-(1-0.9)/2),
                  max = max(tfr_ratio)),
              by = .(N)]  |> 
  ggplot(aes(x = factor(N, ordered = T), group = factor(N), colour = factor(N))) +
  geom_hline(yintercept = 1) +
  geom_jitter(data=sample_obs, aes(x=factor(N, ordered=T), y = tfr_ratio), size=0.2, alpha=0.3) +
  geom_point(aes(y=median), position=position_dodge(width=dodge)) +
  geom_linerange(aes(ymin=lower_80, ymax=upper_80, linewidth = "80%-quantiles"), position=position_dodge(width=dodge)) +
  geom_linerange(aes(ymin=lower_90, ymax=upper_90, linewidth = "90%-quantiles"), position=position_dodge(width=dodge)) +
  geom_errorbar(aes(ymin=min, ymax=max, linewidth = "Min-Max"), position=position_dodge()) +
  scale_linewidth_manual("", values = c(1.5, 1, 0.1)) +
  scale_y_log10("TFR ratio (Simulated)", n.breaks = 10) +
  scale_colour_viridis_d("N:") +
  coord_flip() +
  theme(
    axis.title.y = element_blank(),
    legend.byrow = T
  )



# Reviewer 2 ===================================================================

# R2 C1 ------------------------------------------------------------------------

# Purpose: Look at the subnational and national data
# Aggregate the subnational data

# Redistribute the male population as much as possible so that the data has 
# the smallest variation in sex ratio
asfr_us <- as.data.table(asfr_us)
df <- asfr_us[year==2004, ]
setnames(df, "state", "region")

# Create an age vector
ages <- sort(unique(df$age))

## Create the data formats -----------------------------------------------------

# Create the matrices
mat_births_f <- as.matrix(dcast(df, formula = "age ~ region", value.var="births_female"))[, 2:52]
mat_births_m <- as.matrix(dcast(df, formula = "age ~ region", value.var="births_male"))[, 2:52]
mat_pop_f <- as.matrix(dcast(df, formula = "age ~ region", value.var="pop_female"))[, 2:52]
mat_pop_m_count <- mat_pop_m <- as.matrix(dcast(df, formula = "age ~ region", value.var="pop_male"))[, 2:52]
mat_asfr_f <- as.matrix(dcast(df, formula = "age ~ region", value.var="asfr_female"))[, 2:52]
mat_asfr_m <- as.matrix(dcast(df, formula = "age ~ region", value.var="asfr_male"))[, 2:52]
mat_sr <- mat_pop_m / mat_pop_f

# The goal sr
goal_sr <- rowSums(mat_pop_m) / rowSums(mat_pop_f)
overall_sr <- sum(mat_pop_m) / sum(mat_pop_f)

## Start the algorithm ---------------------------------------------------------

# Set the baseline number of redistributed men
redist_men <- Inf
i <- 0

# Set a factor for the redistribution rate
lambda <- 0.2

while(i < 1000 & redist_men > 15000) {
  
  #if(i %% 10 == 0) {
    cat("Iteration:", i, '\n')
  #}
  
  # Estimate the deviation
  dev <- apply(mat_sr, 2, function(x) log(x / goal_sr))
  
  # Find the position of the state that has the largest age-specific deviation from the target SR
  pos_max_dev <- t(apply(dev, 1, function(x) x == max(x)))
  pos_min_dev <- t(apply(dev, 1, function(x) x == min(x)))
  
  # Ensure positive redistributions
  dev[dev<0] <- 0
  
  # Redistribute the men from the largest deviation to the smallest deviation
  reshuffle_men <- dev[pos_max_dev] * mat_pop_m_count[pos_max_dev]
  
  # Adjuste for the redistribution rate
  reshuffle_men <- round(reshuffle_men * lambda)
  
  # redistribute the men
  mat_pop_m_count[pos_max_dev] <- mat_pop_m_count[pos_max_dev] - reshuffle_men 
  mat_pop_m_count[pos_min_dev] <- mat_pop_m_count[pos_min_dev] + reshuffle_men
  
  # Re-estimate the sex ratio for the new population structure
  mat_sr <- mat_pop_m_count / mat_pop_f
  
  ## Reshuffle men from negative deviations (excess of men) to positive (excess ) ------------------------
  
  # Re-estimate the deviations
  dev <- apply(mat_sr, 2, function(x) log(goal_sr/x))
  
  # Find the position of the state that has the largest age-specific deviation from the target SR
  pos_max_dev <- t(apply(dev, 1, function(x) x == max(x)))
  pos_min_dev <- t(apply(dev, 1, function(x) x == min(x)))
  
  # Ensure positive redistributions
  dev[dev<0] <- 0
  
  # Redistribute the men from the largest deviation to the smallest deviation
  reshuffle_men <- dev[pos_max_dev] * mat_pop_m_count[pos_max_dev]
  
  # Adjuste for the redistribution rate
  reshuffle_men <- round(reshuffle_men * lambda)
  
  # redistribute the men
  mat_pop_m_count[pos_max_dev] <- mat_pop_m_count[pos_max_dev] + reshuffle_men 
  mat_pop_m_count[pos_min_dev] <- mat_pop_m_count[pos_min_dev] - reshuffle_men
  
  # Increase the counter
  i <- i + 1
  
  # Re-estimate the sex ratio for the new population structure
  mat_sr <- mat_pop_m_count / mat_pop_f
  
  # Re-estimate the deviations
  dev <- apply(mat_sr, 2, function(x) log(x / goal_sr))
  
  # Estimate the total number of men that could be redistributed
  redist_men <- sum(abs(dev[dev<0]) * mat_pop_m_count[dev<0]) + sum(dev[dev>0] * mat_pop_m[dev>0])
  
}


# Plot the sex ratios
sr <- mat_pop_m_count / mat_pop_f
plot(ages, sr[, 1], type="l")
for(i in 2:ncol(sr)) {
  lines(ages, sr[, i])
}
points(ages, goal_sr, col="red")


# Estimate the counterfactual asfr for men
mat_asfr_m_count <- mat_births_m / mat_pop_m_count

# Estimate the TFRs
res_count <- data.table("region" =colnames(mat_asfr_m), "TFR men (count)" = colSums(mat_asfr_m_count), "TFR men (observed)"=colSums(mat_asfr_m), "TFR women (observed)" = colSums(mat_asfr_f))
us_count <- data.table("region" = "United States", 
                       "TFR men (count)" = sum(rowSums(mat_births_m) / rowSums(mat_pop_m_count)),
                       "TFR men (observed)"=  sum(rowSums(mat_births_m) / rowSums(mat_pop_m)), 
                       "TFR women (observed)" = sum(rowSums(mat_births_f) / rowSums(mat_pop_f)))

# Bind the data together
us_count <- rbindlist(list(res_count, us_count))

# Estimate the TFR ratios
us_count[, tfr_ratio := `TFR men (observed)` / `TFR women (observed)`]
us_count[, tfr_ratio_count := `TFR men (count)` / `TFR women (observed)`]

# Country level
us_count[, country_level := ifelse(region == "United States", "National", "Regional")]

# Plot the results
ggplot(data=us_count, aes(x=fct_reorder(region, tfr_ratio))) +
  geom_hline(yintercept = 1) +
  geom_linerange(aes(ymin = tfr_ratio, ymax=tfr_ratio_count), colour="grey") +
  geom_point(aes(y = tfr_ratio, colour = "Observed")) + 
  geom_point(aes(y = tfr_ratio_count, colour = "Counterfactual")) +
  geom_text(aes(y = sqrt(tfr_ratio * tfr_ratio_count), label = round(tfr_ratio - tfr_ratio_count, 2)), family="serif", size=3, vjust=-0.2) +
  coord_flip() +
  scale_colour_viridis_d("") +
  scale_y_log10("TFR ratio", n.breaks = 8) +
  theme(axis.title.y=element_blank()) 
ggsave("figures/count_sim_tfr_ratio.pdf", height=20, width=16, unit="cm")


# Estimate the number of births
tot_births_sim <- sum(mat_asfr_m * mat_pop_m_count)
tot_births_obs <- sum(mat_pop_f * mat_asfr_f)
tot_births_obs_m <- sum(mat_pop_m * mat_births_m)

# Difference in births
diff_births <- tot_births_sim - tot_births_obs
rel_diff_births <- round(100 * diff_births / tot_births_obs, 2)


# R2 C4 mat_asfr_m# R2 C4 ------------------------------------------------------------------------

# Load the subnational fertility data
load("data/fert_data_subnational.Rda")

# Define the coordinates
min_x <- 0.5
max_x <- 1.1
min_y <- 0.5
max_y <- 1.1

# Define the position of the subplot window
min_y_subplot <- 3
max_y_subplot <- 8
min_x_subplot <- 0.55
max_x_subplot <- 1.7

# Replot the Figure 2
main <- ggplot(fert, aes(x=tfr_female, y=tfr_male, colour = country, shape = country)) +
  geom_rect(aes(xmin = min_x, xmax=max_x, ymin = min_y, ymax=max_y), fill=NA, colour="black") +
  geom_abline(slope = 1, intercept = 0) +
  geom_point(alpha = 0.5, size = 0.8) +
  scale_x_log10("TFR Women", n.breaks = 15) +
  scale_y_log10("TFR Men", n.breaks = 15) +
  scale_colour_viridis_d("Country", option = "B", direction = -1) +
  scale_shape_manual("Country", values = 15:22) +
  theme(legend.position = c(0.8, 0.2)) +
  guides(colour = guide_legend(override.aes = list(size = 5))) +
  geom_segment(aes(x = min_x, y = max_y, xend = min_x_subplot, yend = max_y_subplot), colour = "grey", linetype = "dashed") +
  geom_segment(aes(x = max_x, y = max_y, xend = max_x_subplot, yend = min_y_subplot), colour = "grey", linetype = "dashed")
  
# Create the subplot
subplot_bl <- ggplot(fert, aes(x=tfr_female, y=tfr_male, colour = country, shape = country)) +
  geom_abline(slope = 1, intercept = 0) +
  geom_point(alpha = 0.5, size = 2) +
  scale_x_log10("", breaks = c(0.6, 0.7, 0.8, 0.9, 1), expand = c(0, 0)) +
  scale_y_log10("", breaks = c(0.6, 0.7, 0.8, 0.9, 1), expand = c(0, 0)) +
  scale_colour_viridis_d("Country", option = "B", direction = -1) +
  scale_shape_manual("Country", values = 15:22) +
  coord_cartesian(xlim = c(min_x, max_x), ylim = c(min_y, max_y)) +
  guides(colour = "none", shape = "none") +
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.title.x=element_blank(),
    axis.title.y=element_blank(),
    #panel.border = element_blank(),
    axis.ticks = element_blank(),
    plot.margin = margin(0, 0, 0, 0)
  )

# Combine the two graphs
main + annotation_custom(ggplotGrob(subplot_bl),
                         xmin = min_x_subplot, 
                         xmax = max_x_subplot,
                         ymin = min_y_subplot,
                         ymax = max_y_subplot)

# Save the figure
ggsave("figures/tfr_ratios.pdf", height=6, width=6)



# Create the time-series plot
fert_data_national <- read.csv("data/raw/fert_data_national.csv")

ggplot(fert, aes(x=year, y = tfr_ratio)) +
  geom_hline(yintercept = 1) +
  geom_line(linewidth = 0.8, aes(group = region, colour = country)) +
  geom_line(data=fert_data_national, aes(colour = country), linewidth = 1.2) +
  geom_point(data=fert_data_national, size = 2, aes(fill = country, shape = country), colour = "white",) +
  scale_x_continuous("Year", expand = c(0, 0)) +
  scale_y_continuous("TFR Men / TFR Women", expand =c(0, 0.02)) + 
  facet_wrap(~ country, scales = "free_x", ncol = 2) +
  scale_colour_viridis_d(option = "D") +
  scale_fill_viridis_d(option = "D") +
  scale_shape_manual(values = 18:25) +
  guides(colour = "none", fill = "none", shape = "none") +
  theme(
    panel.spacing.x = unit(0.75, "cm")
  )
ggsave("figures/tfr_ratios_time.pdf", height=11, width=7)


# Reviewer 3 ===================================================================

## R3. C1. ----------------------------------------------------------------------

## Note: three maps are missing: US, Spain and Colombia

# Load the country-data
source("functions/paths.R")

# Load the fertility data for the subnational units
lapply(paths_countries, function(path) {
  if (str_detect(path, ".csv")) {
    fert_fin <- read.csv(paths_countries$path_fin,
                         encoding = "latin1")
  } else {
    load(path, envir = .GlobalEnv)
  }
})


## Plot the TFR ratios by surface area

# Load the map data
load("data/map_data/combined_map_data.Rda")

# Select the important columns from the map data
map_data <- map_data[, c("country", "region", "year", "tfr_female", "tfr_male", "tfr_ratio")]

## Load the US map
us_map <- usmap::us_map(regions="state")
tfr_usa <- as.data.table(asfr_us)
tfr_usa <- tfr_usa[, .(tfr_male = sum(asfr_male),
                       tfr_female = sum(asfr_female),
                       tfr_ratio = sum(asfr_male) / sum(asfr_female)),
                   by = .(state, year)]
us_map <- merge(us_map, tfr_usa, by.x="full", by.y="state")
us_map <- us_map[, c("full", "year", "tfr_male", "tfr_female", "tfr_ratio")]
us_map <- us_map |> rename(region = full) |> mutate(country="United States")
us_map <- st_transform(us_map, "EPSG:3035")
st_geometry(us_map) <- "geometry"
us_map$surface_area <- as.numeric(st_area(us_map)) / 1e+6

## Load the Spanish map
map_files_spain <- list.files("data/map_spain_provinces", ".shp$", full.names=T)
map_spain <- read_sf(map_files_spain)
map_spain <- map_spain[, 1:3]
asfr_esp <- asfr_esp_reg[asfr_esp_reg$region != "", ]
asfr_esp <- as.data.table(asfr_esp)
tfr_esp <- asfr_esp[, .(country = "Spain",
                        tfr_female = sum(asfr_female * 5, na.rm=T),
             tfr_male = sum(asfr_male * 5, na.rm=T),
             tfr_ratio = sum(asfr_male * 5, na.rm=T)/sum(asfr_female * 5, na.rm=T)),
         by = .(region, year)]
map_spain$region <- recode_spanish_provinces(map_spain$Official_Na)
map_spain <- map_spain[, "region"]
map_esp <- merge(map_spain, tfr_esp, by="region", all.x=T, all.y=T)
map_esp <- st_transform(map_esp, "EPSG:3035")
map_esp$surface_area <- as.numeric(st_area(map_esp)) / 1e+6

## Load the Colombian map
map_col <- read_sf(list.files("data/columbia_map/", pattern=".shp$", full.names=T)[2])
map_col <- map_col[, c("ADM1_ES")]
tfr_col <- asfr_col[, .(country="Colombia",
                        tfr_ratio = sum(asfr_male * 5, na.rm=T)/sum(asfr_female * 5, na.rm=T),
                        tfr_male = sum(asfr_male * 5, na.rm=T),
                        tfr_female = sum(asfr_female * 5, na.rm=T)), by=.(region, year)]

# Harmonize the region names
map_col$ADM1_ES[map_col$ADM1_ES == "Bolívar"] <- "Bolivar"
map_col$ADM1_ES[map_col$ADM1_ES == "Archipiélago de San Andrés, Providencia y Santa Catalina"] <- "Archipelago of San Andrés, Providencia and Santa Catalina"
map_col$ADM1_ES[map_col$ADM1_ES == "Chocó"] <- "Choco"
map_col$ADM1_ES[map_col$ADM1_ES == "Bogotá, D.C."] <- "Bogotá"
map_col$ADM1_ES[map_col$ADM1_ES == "Córdoba"] <- "Cordoba"
map_col$ADM1_ES[map_col$ADM1_ES == "La Guajira" ] <- "La guajira"
map_col$ADM1_ES[map_col$ADM1_ES == "Boyacá"] <- "Boyaca"
map_col$ADM1_ES[map_col$ADM1_ES == "Caquetá"] <- "Caqueta"

# Rename the spanish names into english
col <- merge(map_col, tfr_col, by.x="ADM1_ES", by.y="region", all.x=F, all.y=F)
col <- col |> rename(region = ADM1_ES)

# Set the coordinate system
col$surface_area <- as.numeric(st_area(col)) / 1e+6
col <- st_transform(col, "EPSG:3035")

## Combine the maps ------------------------------------------------------------

# Check and transform to a projected CRS (e.g., UTM) for accurate area
shape_proj <- st_transform(map_data, 32633)
map_data$surface_area <- as.numeric(st_area(shape_proj))/1e+6

# Bind the data together
map_data <- bind_rows(map_data, col, map_esp, us_map)

# Plot the TFR ratios by population size ---------------------------------------

# Estimate the population size for Colombia
pop_size_col <- asfr_col[, .(pop_size = sum(pop_males + pop_females)), by = .(region, year)]

# Estimate the population size for Germany
asfr_deu <- as.data.table(asfr_deu)
pop_size_deu <- asfr_deu[, .(pop_size = sum(exposure_female + exposure_male, na.rm=T)), by = .(region, year)]

# Estimate the population size for the US
asfr_us <- as.data.table(asfr_us)
pop_size_usa <- asfr_us[, .(pop_size = sum(pop_female + pop_male)), by = .(state, year)]
setnames(pop_size_usa, old="state", new="region")

# Estimate the population size for Spain
pop_size_esp <- asfr_esp_reg[region != "", .(pop_size = sum(exposure_female + exposure_male)), by = .(region, year)]

# Estimate the population size for France
pop_size_fra <- asfr_fra[, .(pop_size = sum(exposure_female + exposure_male, na.rm=T)), by = .(region, year)]

# Estimate the population size for Australia
load("U:/data/aus/fertility_rates/data/asfr_pop_aus.Rda")
d <- as.data.table(d)
pop_size_aus <- d[, .(pop_size=sum(exposure_male + exposure_female, na.rm=T)), by = .(region, year)]

# Estimate the population size for Finland
pop_size_fin <- fread("raw/pop_finland_reproductive_age.csv")
pop_size_fin <- pop_size_fin[, .(pop_size = sum(`Total Population 31 Dec`)), by = .(Area, Year)]
setnames(pop_size_fin, old=names(pop_size_fin), new=c("region", "year", "pop_size"))
pop_size_fin$region <- str_remove(pop_size_fin$region, "^.{4}")
pop_size_fin$region[pop_size_fin$region == "Southern Finland"] <- "Etela-Suomi"
pop_size_fin$region[pop_size_fin$region == "Western Finland"] <- "Lansi-Suomi"
pop_size_fin$region[pop_size_fin$region == "Northern and Eastern Finland"] <- "Pohjois-ja Ita-Suomi"

# Estimate the population size for Mexico
asfr_mex_reg <- as.data.table(asfr_mex_reg)
pop_size_mex <- asfr_mex_reg[, .(pop_size = sum(exposure_female + exposure_male, na.rm=T)), by = .(region, year)]

# Combine the population sizes
pop_size <- rbindlist(mget(ls(pattern = "^pop_size_[a-z]{3}")))

# Merge the population size with the map data
map_data <- merge(map_data, pop_size, by=c("region", "year"), all=T)

# Estimate the populaton density
map_data$pop_density <- map_data$pop_size / map_data$surface_area

# Filter the non-missing observations
map_data <- map_data[!is.na(map_data$tfr_ratio), ]

## Plot the results ----------------------------

# Plot the relationship between surface area and tfr ratio
plot_surface <- ggplot(data = map_data, aes(x=surface_area, y=tfr_ratio, colour=country)) +
  geom_smooth(aes(group=country), method = "lm", se=F, formula = "y~x") +
  geom_hline(yintercept = 1, linetype="dashed") +
  geom_point(alpha=0.3, size=0.7) +
  #geom_line(aes(colour=country, group = region)) +
  scale_x_log10("Surface area (km^2)", labels = scales::unit_format(unit = "K", scale = 1e-3), n.breaks=8) +
  scale_y_log10("TFR ratio (TFR men / TFR women)", n.breaks=10) +
  scale_colour_viridis_d("Country")

# Plot the relationship between surface area and tfr ratio
plot_popsize <- ggplot(data = map_data, aes(x=pop_size, y=tfr_ratio, colour=country)) +
  geom_smooth(aes(group=country), method = "lm", se=F, formula = "y~x") +
  geom_hline(yintercept = 1, linetype="dashed") +
  geom_point(alpha=0.3, size=0.7) +
  #geom_line(aes(colour=country, group = region)) +
  scale_x_log10("Population size (at reproductive age)", labels = scales::unit_format(unit = "K", scale = 1e-3), expand=c(0, 0), n.breaks = 10) +
  scale_y_log10("TFR ratio (TFR men / TFR women)", n.breaks=10) +
  scale_colour_viridis_d("Country")

# Plot the TFR ratios by population density = population size / surface area
plot_pop_density <- ggplot(data = map_data, aes(x=pop_density, y=tfr_ratio, colour=country)) +
  geom_smooth(aes(group=country), method = "lm", se=F, formula = "y~x") +
  geom_hline(yintercept = 1, linetype="dashed") +
  geom_point(alpha=0.3, size=0.7) +
  #geom_line(aes(colour=country, group = region)) +
  scale_x_log10("Population density (population/km^2)", expand=c(0, 0), n.breaks = 10) +
  scale_y_log10("TFR ratio (TFR men / TFR women)", n.breaks = 10) +
  scale_colour_viridis_d("Country")

# Assemble the results
plot_unit_combined <- (plot_surface / plot_popsize) / plot_pop_density + plot_annotation(tag_levels = "A") + plot_layout(guides = "collect")
ggsave(plot_unit_combined, filename="figures/plot_unit_size_combined.pdf", height=25, width=15, unit="cm")

## Use models to test relationship ---------------------------------------------

## Run a varying intercept model
mod_surface <- lmer(log(tfr_ratio) ~ (1 + log(surface_area) | country), data = map_data)
mod_pop_size <- lmer(log(tfr_ratio) ~ (1 + log(pop_size) | country), data = map_data)
mod_pop_density <- lmer(log(tfr_ratio) ~ (1 + log(pop_density) | country), data = map_data)

# Collect the model results
models <- mget(ls(pattern = "^mod_"))

# Create a regression table
texreg(models)

### END ########################################################################