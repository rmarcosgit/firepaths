library(plantecophys)
library(terra)
library(tictoc)
library(tidyverse)
rm(list=ls())
FM <- function(rh,temp){
  # round(6.8+27.43*exp(-1.05*RHtoVPD(rh,temp)),2) #FM
  a =round(0.8+20.43*exp(-0.34*RHtoVPD(rh,temp)),2)
  return(a)
}

MODEL=Models[6]
Models <- c("ACCESS-CM2","CNRM-ESM2-1","CanESM5","EC-EARTH3","MPI-ESM1-2-HR","MRI-ESM2-0")
ssp <- c("ssp126","ssp245","ssp370","ssp585")

for(MODEL in Models){
  for (SSP in ssp) {
    if(file.exists(paste0("C:/Users/Pere Gelabert/OneDrive - udl.cat/clip_clim/",MODEL,"/dfmc/dfmc_",MODEL,"_",SSP ,"_clip.nc"))){
      print("next")
      next
    }    
    
    
    r.RHMean <- rast(list.files("C:/Users/Pere Gelabert//OneDrive - udl.cat/clip_clim",
                               pattern = "HRMean",
                               recursive = T,
                               full.names = T) %>% .[str_detect(.,SSP)]%>% .[str_detect(.,MODEL)])
    print(varnames(r.RHMean))
    
    
    r.Tmean <- rast(list.files("C:/Users/Pere Gelabert//OneDrive - udl.cat/clip_clim",
                               pattern = "TMean",
                               recursive = T,
                               full.names = T) %>% .[str_detect(.,SSP)] %>% .[str_detect(.,MODEL)])
    
    print(varnames(r.Tmean))
    message("data loaded")
    tic()
    dfmc <- lapp(terra::sds(r.RHMean,r.Tmean),fun=FM)  
    toc()
    varnames(dfmc) <- "dfmc"
    longnames(dfmc) <- "Dead Fuel Moisture Content"
    names(dfmc) <- paste0("dfmc_",1:nlyr(dfmc))
    
    message("DFMC done")
    dir.create(paste0("C:/Users/Pere Gelabert//OneDrive - udl.cat/clip_clim/",MODEL,"/dfmc/"))
    
    
    terra::writeCDF(dfmc,
                    paste0("C:/Users/Pere Gelabert/OneDrive - udl.cat/clip_clim/",MODEL,"/dfmc/dfmc_",MODEL,"_",SSP ,"_clip.nc"),
                    unit="%")
    message("NETCDF Saved")
    
  }
}

function (RH, TdegC, Pa = 101) 
{
  esatval <- esat(TdegC, Pa)
  
  return(VPD)
}

Pa= 101
a <- 611.21
b <- 17.502
c <- 240.97
f <- 1.0007 + 3.46 * 10^-8 * Pa * 1000

esatval <- f * a * (exp(b * Temp/(c + Temp)))
e <- (RH/100) * esatval
VPD <- (esatval - e)/1000
DFMC =round(0.8+20.43*exp(-0.34*VPD),2)
