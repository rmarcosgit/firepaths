library(tidyverse)
library(terra)
library(tictoc)
library(sf)

Models <- c("ACCESS-CM2","CNRM-ESM2-1","CanESM5","EC-EARTH3","MPI-ESM1-2-HR","MRI-ESM2-0")

ssp <- c("ssp126","ssp245","ssp370","ssp585")

for(MODEL in Models){
  for (SSP in ssp) {
    
 tic()

r.RHMax <- rast(list.files("C:/Users/Pere Gelabert//OneDrive - udl.cat/clip_clim",
                           pattern = "HRMax",
                           recursive = T,
                           full.names = T) %>% .[str_detect(.,SSP)]%>% .[str_detect(.,MODEL)])
print(varnames(r.RHMax))


r.RHMin <- rast(list.files("C:/Users/Pere Gelabert//OneDrive - udl.cat/clip_clim",
                           pattern = "HRMin",
                           recursive = T,
                           full.names = T) %>% .[str_detect(.,SSP)] %>% .[str_detect(.,MODEL)])
print(varnames(r.RHMin))
message("data loaded")

rh.mean <- mean(r.RHMin,r.RHMax)
message("RH mean done")
dir.create(paste0("C:/Users/Pere Gelabert//OneDrive - udl.cat/clip_clim/",MODEL,"/HRMean/"))


terra::writeCDF(rh.mean,paste0("C:/Users/Pere Gelabert/OneDrive - udl.cat/clip_clim/",MODEL,"/HRMean/HRMean_",MODEL,"_",SSP ,"_clip.nc"),
                varname="RHMean", 
                longname= "Daily Mean Relative Humidity",
                unit=unique(units(r.RHMin)))
message("NETCDF Saved")
toc()
  }
}

for(MODEL in Models){
  for (SSP in ssp) {
    
    tic()
    
    r.TMax <- rast(list.files("C:/Users/Pere Gelabert//OneDrive - udl.cat/clip_clim",
                               pattern = "TMax",
                               recursive = T,
                               full.names = T) %>% .[str_detect(.,SSP)]%>% .[str_detect(.,MODEL)])
    print(varnames(r.TMax))
    
    
    r.TMin <- rast(list.files("C:/Users/Pere Gelabert//OneDrive - udl.cat/clip_clim",
                               pattern = "TMin",
                               recursive = T,
                               full.names = T) %>% .[str_detect(.,SSP)] %>% .[str_detect(.,MODEL)])
    print(varnames(r.TMin))
    message("data loaded")
    
    TMean <- 0.606*r.TMax+0.394*r.TMin
    # varnames(TMean) <- "TMean"
    # longnames(TMean) <- "Daily Mean Temperature"
    # names(TMean) <- paste0("TMean_",1:nlyr(TMean))
    names(TMean) <-  paste0("TMean_",1:nlyr(TMean))
    message("TMean done")
    dir.create(paste0("C:/Users/Pere Gelabert//OneDrive - udl.cat/clip_clim/",MODEL,"/TMean/"))
    
    
    terra::writeCDF(TMean,paste0("C:/Users/Pere Gelabert/OneDrive - udl.cat/clip_clim/",MODEL,"/TMean/TMean_",MODEL,"_",SSP ,"_clip.nc"),
                    longname= "Daily Mean Temperature",
                    varname = "TMean",
                    unit="ºC",
                    overwrite=T)
    message("NETCDF Saved")
    toc()
  }
}






