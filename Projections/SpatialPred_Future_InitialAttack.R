library(tidyverse)
library(terra)
library(sf)
library(lubridate)
library(caret)

setwd('C:/Users/Pere/OneDrive - udl.cat/NoSync/03-Firepaths/Initial_attack/')
load("./results/1998-2016/list_models.RData")
load("./results/1998-2016/list_auc.RData")

# Create a dataframe of dates and filter for summer months
dates <- data.frame(dates = seq.Date(as.Date("2015-01-01"), as.Date("2100-12-31"), by = "day")) %>% 
  mutate(year = year(dates), pos = 1:nrow(.)) %>% 
  filter(str_detect(dates, paste(c('-06-', '-07-', '-08-', '-09-'), collapse = "|")))

# Define models and scenarios
Models <- c("ACCESS-CM2", "CNRM-ESM2-1", "CanESM5", "EC-EARTH3", "MPI-ESM1-2-HR", "MRI-ESM2-0")
ssp <- c("ssp126", "ssp245", "ssp370", "ssp585")



model_select <- aucs %>% bind_rows() %>% 
  mutate(
         diff = abs(auc - aucs %>% bind_rows()  %>% 
                      dplyr::select(auc) %>% 
                        summarise(median(auc)) %>% pull())) %>% 
  filter(diff == min(diff)) %>% 
  select(model) %>% pull()

model_sel <- models[[model_select]]




# Load and preprocess the zone raster
zone <- rast('./Burnable_Noburnable_Covers_CLC_2018.tif')
zone[zone != 1] <- NA

# Load and preprocess the area of interest (AOI)
aoi <- st_read("./FirePaths_AOI.shp") %>% 
  st_transform(crs(zone)) %>% st_union() %>% vect(.)

r.ref <- rast(ext(aoi), res=c(250,250),crs=crs(aoi))
zone <- crop(zone, r.ref) %>% resample(.,r.ref)

# Load and preprocess other variables
viewRoad <- rast('variables/Viewshed_roads.tif')%>% 
  project(.,crs(r.ref)) %>% 
  resample(.,r.ref)

viewTown <- rast('variables/Viewshed_towns.tif')%>% 
  project(.,crs(r.ref)) %>% 
  resample(.,r.ref)

distRoad <- rast('variables/Access_Road.tif')%>% 
  project(.,crs(r.ref)) %>% 
  resample(.,r.ref)

distPath <- rast('variables/Cost_Distance_Pahts.tif')%>% 
  project(.,crs(r.ref)) %>% 
  resample(.,r.ref)

distTrack <- rast('variables/Cost_Distance_Tracks.tif')%>% 
  project(.,crs(r.ref)) %>% 
  resample(.,r.ref)


distAir <- rast('variables/Heliport_Distance.tif')%>% 
  project(.,crs(r.ref)) %>% 
  resample(.,r.ref)


vegHei <- rast('variables/Vegetation_height.tif') %>% 
  project(.,crs(r.ref)) %>% 
  resample(.,r.ref)

# Combine variables into a single raster stack
r <- c(viewRoad,viewTown,distRoad,distTrack,distPath,distAir,vegHei)
names(r) <- c('viewRoad','viewTown','distRoad','distTrack','distPath','distAir','vegHeight')
r$NF <- 1





# Loop over each model and scenario
for (MODEL in Models) {
  for (SSP in ssp) {
    # Load the daily fuel moisture content (DFMC) rasters for the given model and scenario
    r.dfmc <- rast(list.files("./weather/clip_clim_meteogrid/",
                              pattern = "dfmc",
                              recursive = TRUE,
                              full.names = TRUE) %>% .[str_detect(., SSP)] %>% .[str_detect(., MODEL)])
    
    
    r.ws <- rast(list.files("./weather/clip_clim_meteogrid/",
                              pattern = "windspeed",
                              recursive = TRUE,
                              full.names = TRUE) %>% .[str_detect(., SSP)] %>% .[str_detect(., MODEL)])
    # Loop over each year from 2015 to 2100
    for (yr in 2015:2100) {
      # Skip if the output file already exists
      if (file.exists(paste0("./results/Future/250m/", MODEL, "/", SSP, "/InitialAttack_", MODEL, "_", SSP, "_", yr, ".tif"))) {
        message(paste0(MODEL, "-", SSP, "-", yr, ": SKIPPED"))
        next
      }
      
      message(paste0(MODEL, "-", SSP, "-", yr))
      
      
      # Get the positions of the dates for the current year
      position <- dates %>% filter(year == yr) %>% select(pos) %>% pull()
      
      # Calculate the median DFMC for the current year and preprocess it
      r.dfmc_ <- app(r.dfmc[[position]], "median") %>% project("epsg:3035")
      names(r.dfmc_) <- "dfmc"
      r.dfmc_ <- resample(r.dfmc_,r.ref, "near")
      
      r.ws_ <- app(r.ws[[position]], "median") %>% project("epsg:3035")
      names(r.ws_) <- "ws"
      r.ws_ <- resample(r.ws_,r.ref, "near")
      # Combine all variables into a single raster stack
      r2 <- c(r.ws_, r.dfmc_, r)
      names(r2)
      
      # Predict the probability of human ignition
      p <- predict(r2, model_sel, type = "prob", na.rm = TRUE)
      pred <- p$Success * zone
      
      # Create directories for saving results if they do not exist
      dir.create(paste0("./results/Future/250m/"), showWarnings = FALSE)
      dir.create(paste0("./results/Future/250m/", MODEL), showWarnings = FALSE)
      dir.create(paste0("./results/Future/250m/", MODEL, "/", SSP), showWarnings = FALSE)
      
      # Save the prediction raster
      writeRaster(pred, paste0("./results/Future/250m/", MODEL, "/", SSP, "/InitialAttack_", MODEL, "_", SSP, "_", yr, ".tif"), overwrite = TRUE)
    }
  }
}

df_list <- list()
r.ref2 <- rast(ext(aoi), res=c(9000,9000),crs=crs(aoi))
r2 <- c(r %>% resample(.,r.ref2))
zone <- zone %>% resample(.,r.ref2,"near")
# Loop over each model and scenario
for (MODEL in Models) {
  for (SSP in ssp) {
    # Load the daily fuel moisture content (DFMC) rasters for the given model and scenario
    r.dfmc <- rast(list.files("./weather/clip_clim_meteogrid/",
                              pattern = "dfmc",
                              recursive = TRUE,
                              full.names = TRUE) %>% .[str_detect(., SSP)] %>% .[str_detect(., MODEL)])
    r.ws <- rast(list.files("./weather/clip_clim_meteogrid/",
                            pattern = "windspeed",
                            recursive = TRUE,
                            full.names = TRUE) %>% .[str_detect(., SSP)] %>% .[str_detect(., MODEL)])
    
    # Loop over each year from 2015 to 2100
    for (yr in 2015:2100) {
      # Skip if the output file already exists
      if (file.exists(paste0("./results/Future/9km/", MODEL, "/", SSP, "/InitialAttack_", MODEL, "_", SSP, "_", yr, ".tif"))) {
        message(paste0(MODEL, "-", SSP, "-", yr, ": SKIPPED"))
        next
      }
      
      message(paste0(MODEL, "-", SSP, "-", yr))
      
      
      # Get the positions of the dates for the current year
      position <- dates %>% filter(year == yr) %>% select(pos) %>% pull()
      
      # Calculate the median DFMC for the current year and preprocess it
      r.dfmc_ <- app(r.dfmc[[position]], "median") %>% project("epsg:3035")
      names(r.dfmc_) <- "dfmc"
      r.dfmc_ <- resample(r.dfmc_,r.ref2, "near")
      
      r.ws_ <- app(r.ws[[position]], "median") %>% project("epsg:3035")
      names(r.ws_) <- "ws"
      r.ws_ <- resample(r.ws_,r.ref2, "near")
      # Combine all variables into a single raster stack
      r3 <- c(r.ws_, r.dfmc_, r2)
      
      
      # Predict the probability of human ignition
      p <- predict(r3, model_sel, type = "prob", na.rm = TRUE)
      pred <- p$Success * zone
      
      # Create directories for saving results if they do not exist
      dir.create(paste0("./results/Future/9km/"), showWarnings = FALSE)
      dir.create(paste0("./results/Future/9km/", MODEL), showWarnings = FALSE)
      dir.create(paste0("./results/Future/9km/", MODEL, "/", SSP), showWarnings = FALSE)
      
      # Save the prediction raster
      writeRaster(pred, paste0("./results/Future/9km/", MODEL, "/", SSP, "/InitialAttack_", MODEL, "_", SSP, "_", yr, ".tif"), overwrite = TRUE)
      df_list[[length(df_list)+1]] <- as.data.frame(pred) %>% mutate(ssp=SSP,Model=MODEL,year=yr)
    }
  }
}

future_df <- df_list %>% bind_rows()
save(future_df,file="./results/Future/future_df.RData")
