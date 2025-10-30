# Load necessary libraries
library(tidyverse)
library(terra)
library(sf)
library(lubridate)
library(caret)

# Set working directory
setwd('D:/OneDrive - udl.cat/NoSync/03-Firepaths/human_ignition/')

# Define models and scenarios
Models <- c("ACCESS-CM2", "CNRM-ESM2-1", "CanESM5", "EC-EARTH3", "MPI-ESM1-2-HR", "MRI-ESM2-0")
ssp <- c("ssp126", "ssp245", "ssp370", "ssp585")

# Create a dataframe of dates and filter for summer months
dates <- data.frame(dates = seq.Date(as.Date("2015-01-01"), as.Date("2100-12-31"), by = "day")) %>% 
  mutate(year = year(dates), pos = 1:nrow(.)) %>% 
  filter(str_detect(dates, paste(c('-06-', '-07-', '-08-', '-09-'), collapse = "|")))

# Load model results and select the model closest to the median AUC
load(paste0("./results/1998-2016/modelos_1998-2016_popdens_GHS.RData"))

model_select <- aucs %>% sapply(., c) %>% 
  data.frame(auc = .) %>% 
  mutate(model = 1:nrow(.),
         diff = abs(auc - aucs %>% sapply(., c) %>% 
                      data.frame(auc = .) %>% 
                      bind_rows() %>% 
                      summarise(median(auc)) %>% 
                      pull())) %>% 
  filter(diff == min(diff)) %>% 
  select(model) %>% pull()

model_sel <- models[[model_select]]

# Clean environment
rm(list=setdiff(ls(), c("Models","ssp","model_sel","dates")))
gc()

# List population density files
PopDens_files <- list.files("./Variables/PopDens/", full.names = TRUE)
# Load and preprocess the zone raster
zone <- rast('./Burnable_Noburnable_Covers_CLC_2018.tif')
zone[zone != 1] <- NA

# Load and preprocess the area of interest (AOI)
aoi <- st_read("D:/OneDrive - udl.cat/NoSync/03-Firepaths/Initial_attack/FirePaths_AOI.shp") %>% 
  st_transform(crs(zone)) %>% st_union() %>% vect(.)

ras.ref <- rast(ext(aoi), res=c(250,250),crs=crs(aoi))
zone <- crop(zone, ras.ref) %>% resample(.,ras.ref)

# Load and preprocess other variables
roads <- rast('Variables/Distance_to_all_roads.tif') %>% project('epsg:3035') %>% resample(ras.ref)
wai <- rast('Variables/wai1.tif') %>% project('epsg:3035') %>% resample(ras.ref)
wui <- rast('Variables/wui1.tif') %>% project('epsg:3035') %>% resample(ras.ref)
fuels <- rast('Variables/fuel_map.tif') %>% resample(ras.ref, 'near')
fuels[is.na(fuels)] <- 0
fuels$fuels <- as.factor(fuels$fuel_map)
fuels <- fuels$fuels

# Combine variables into a single raster stack
r <- c(wai, wui, roads, fuels)
rm(list=c("wai","wui","roads","fuels"))
names(r) <- c("wai", "wui", "roads", "fuels")




# Loop over each model and scenario
for (MODEL in Models) {
  for (SSP in ssp) {
    # Load the daily fuel moisture content (DFMC) rasters for the given model and scenario
    r.dfmc <- rast(list.files("D:/OneDrive - udl.cat/NoSync/03-Firepaths/Initial_attack/weather/clip_clim_meteogrid/",
                              pattern = "dfmc",
                              recursive = TRUE,
                              full.names = TRUE) %>% .[str_detect(., SSP)] %>% .[str_detect(., MODEL)])
    
    
    
    # Loop over each year from 2015 to 2100
    for (yr in 2015:2100) {
      # Skip if the output file already exists
      if (file.exists(paste0("./results/Future/250m/", MODEL, "/", SSP, "/HumanIgnition_", MODEL, "_", SSP, "_", yr, ".tif"))) {
        message(paste0(MODEL, "-", SSP, "-", yr, ": SKIPPED"))
        next
      }
      
      message(paste0(MODEL, "-", SSP, "-", yr))
      
      # Load and preprocess population density data for the current year
      PopDens <- rast(PopDens_files %>% .[str_detect(., substr(SSP, 1, 4))] %>% 
                        .[str_detect(., paste0(yr - yr %% 10))]) %>% project("epsg:3035") %>% 
        resample(ras.ref, "near")
      names(PopDens) <- "popdens"
      
      # Get the positions of the dates for the current year
      position <- dates %>% filter(year == yr) %>% select(pos) %>% pull()
      
      # Calculate the median DFMC for the current year and preprocess it
      r.dfmc_ <- app(r.dfmc[[position]], "median") %>% project("epsg:3035")
      names(r.dfmc_) <- "dfmc"
      r.dfmc_ <- resample(r.dfmc_,ras.ref, "near")
      
      # Combine all variables into a single raster stack
      r2 <- c(r.dfmc_, PopDens, r)
      r2$fuels <- as.int(r2$fuels)
      
      # Predict the probability of human ignition
      p <- predict(r2, model_sel, type = "prob", na.rm = TRUE)
      pred <- p$Presence * zone
      
      # Create directories for saving results if they do not exist
      dir.create(paste0("./results/Future/250m/"), showWarnings = FALSE)
      dir.create(paste0("./results/Future/250m/", MODEL), showWarnings = FALSE)
      dir.create(paste0("./results/Future/250m/", MODEL, "/", SSP), showWarnings = FALSE)
      
      # Save the prediction raster
      writeRaster(pred, paste0("./results/Future/250m/", MODEL, "/", SSP, "/HumanIgnition_", MODEL, "_", SSP, "_", yr, ".tif"), overwrite = TRUE)
    }
  }
}

df_list <- list()
ras.ref2 <- rast(ext(aoi), res=c(9000,9000),crs=crs(aoi))
r2 <- c(r[[c(1,2,3)]] %>% resample(.,ras.ref2),r[[4]] %>% resample(.,ras.ref2,"near"))
zone <- zone %>% resample(.,ras.ref2,"near")
# Loop over each model and scenario
for (MODEL in Models) {
  for (SSP in ssp) {
    # Load the daily fuel moisture content (DFMC) rasters for the given model and scenario
    r.dfmc <- rast(list.files("D:/OneDrive - udl.cat/NoSync/03-Firepaths/Initial_attack/weather/clip_clim_meteogrid/",
                              pattern = "dfmc",
                              recursive = TRUE,
                              full.names = TRUE) %>% .[str_detect(., SSP)] %>% .[str_detect(., MODEL)])
    
    # Loop over each year from 2015 to 2100
    for (yr in 2015:2100) {
      # Skip if the output file already exists
      if (file.exists(paste0("./results/Future/9km/", MODEL, "/", SSP, "/HumanIgnition_", MODEL, "_", SSP, "_", yr, ".tif"))) {
        message(paste0(MODEL, "-", SSP, "-", yr, ": SKIPPED"))
        next
      }
      
      message(paste0(MODEL, "-", SSP, "-", yr))
      
      # Load and preprocess population density data for the current year
      PopDens <- rast(PopDens_files %>% .[str_detect(., substr(SSP, 1, 4))] %>% 
                        .[str_detect(., paste0(yr - yr %% 10))]) %>% project("epsg:3035") %>% 
        resample(ras.ref2, "near")
      names(PopDens) <- "popdens"
      
      # Get the positions of the dates for the current year
      position <- dates %>% filter(year == yr) %>% select(pos) %>% pull()
      
      # Calculate the median DFMC for the current year and preprocess it
      r.dfmc_ <- app(r.dfmc[[position]], "median") %>% project("epsg:3035")
      names(r.dfmc_) <- "dfmc"
      r.dfmc_ <- resample(r.dfmc_,ras.ref2, "near")
      
      # Combine all variables into a single raster stack
      r3 <- c(r.dfmc_, PopDens, r2)
      r3$fuels <- as.int(r3$fuels)
      
      # Predict the probability of human ignition
      p <- predict(r3, model_sel, type = "prob", na.rm = TRUE)
      pred <- p$Presence * zone
      
      # Create directories for saving results if they do not exist
      dir.create(paste0("./results/Future/9km/"), showWarnings = FALSE)
      dir.create(paste0("./results/Future/9km/", MODEL), showWarnings = FALSE)
      dir.create(paste0("./results/Future/9km/", MODEL, "/", SSP), showWarnings = FALSE)
      
      # Save the prediction raster
      writeRaster(pred, paste0("./results/Future/9km/", MODEL, "/", SSP, "/HumanIgnition_", MODEL, "_", SSP, "_", yr, ".tif"), overwrite = TRUE)
      df_list[[length(df_list)+1]] <- as.data.frame(pred) %>% mutate(ssp=SSP,Model=MODEL,year=yr)
      }
  }
}

future_df <- df_list %>% bind_rows()
save(future_df,file="./results/Future/future_df.RData")