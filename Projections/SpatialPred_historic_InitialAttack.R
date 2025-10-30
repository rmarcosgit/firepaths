library(tidyverse)
library(terra)
library(sf)
library(lubridate)
library(caret)
library(ROCR)
library(tictoc)

setwd('C:/Users/Pere/OneDrive - udl.cat/NoSync/03-Firepaths/Initial_attack/')
load("./results/1998-2016/list_models.RData")

# Load and preprocess the area of interest (AOI)
aoi <- st_read("C:/Users/Pere/Desktop/FirePaths_AOI.shp") %>% 
  st_transform(crs(zone)) %>% st_union() %>% vect(.)

ras.ref <- rast(ext(aoi), res=c(250,250),crs=crs(aoi))
zone <- crop(zone, ras.ref) %>% resample(.,ras.ref)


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

ws.mean <- rast("./weather/ws_median.tif") %>%
  project(.,crs(r.ref)) %>% 
  resample(.,r.ref, "near")

dfmc.mean <- rast("./weather/dfmc_median.tif")%>%
  project(.,crs(r.ref)) %>% 
  resample(.,r.ref, "near")

r <- c(dfmc.mean, ws.mean,viewRoad,viewTown,distRoad,distTrack,distPath,distAir,vegHei)
names(r) <- c('dfmc','ws','viewRoad','viewTown','distRoad','distTrack','distPath','distAir','vegHeight')
r$NF <- 1

# Create AOI --------------------------------------------------------------

zone <- rast('./Burnable_Noburnable_Covers_CLC_2018.tif')
zone <- crop(zone,r.ref)
zone <- resample(zone,r.ref,'near')
zone[zone!=1] <- NA


for(i in 1:100){
  print(i)
  p <- predict(r,models[[i]],type="prob",na.rm=T)
  pred <- p$Success*zone
  writeRaster(pred,paste0("./results/1998-2016/NatRes/InitialAttack_Historic_NatRes-population_250m_",i,".tif"))
}

