library(terra)
library(cffdrs)
library(tidyverse)
library(tictoc)

setwd("C:/Users/Pere/OneDrive - udl.cat/NoSync/03-Firepaths/")


Models <- c("ACCESS-CM2","CNRM-ESM2-1","CanESM5","EC-EARTH3","MPI-ESM1-2-HR","MRI-ESM2-0")
Models <- c("ACCESS-CM2","CNRM-ESM2-1")
ssp <- c("ssp126","ssp245","ssp370","ssp585")

for(MODEL in Models){
  for (SSP in ssp) {
    message(paste0("Starting::: ", MODEL, "-",SSP))
    tic()
    rs <- list.files("./Initial_attack/weather/clip_clim_meteogrid/",
                     pattern = ".nc$",
                     recursive = T) %>% .[str_detect(.,SSP)]%>% .[str_detect(.,MODEL)] %>% 
      .[str_detect(.,paste(c('TMean','tpr',"windspeed","RHMean"),collapse="|"))]
    
    rh <- rast(paste0("./Initial_attack/weather/clip_clim_meteogrid/",rs[1]))
    temp <- rast(paste0("./Initial_attack/weather/clip_clim_meteogrid/",rs[2]))
    pr <- rast(paste0("./Initial_attack/weather/clip_clim_meteogrid/",rs[3]))
    ws <- rast(paste0("./Initial_attack/weather/clip_clim_meteogrid/",rs[4]))
    
    
    
    for(YEAR in c(2016:2100)){
      message("subsetting rasters")
      if(file.exists(paste0("./Initial_attack/weather/clip_clim_meteogrid/",
                            MODEL,
                            "/FWI/FWI_",
                            MODEL,
                            "_",SSP,
                            "_",YEAR,"_clip.tif"))){
        next
      }
      rh_s <- subset(rh, time(rh) > as.Date(paste0(YEAR-1,"-10-01")) & time(rh) <= as.Date(paste0(YEAR,"-12-31")))
      temp_s <- subset(temp, time(temp) > as.Date(paste0(YEAR-1,"-10-01")) & time(temp) <= as.Date(paste0(YEAR,"-12-31")))
      pr_s <- subset(pr, time(pr) > as.Date(paste0(YEAR-1,"-10-01")) & time(pr) <= as.Date(paste0(YEAR,"-12-31")))
      ws_s <- subset(ws, time(ws) > as.Date(paste0(YEAR-1,"-10-01")) & time(ws) <= as.Date(paste0(YEAR,"-12-31")))
      
      message("creating DataFrame")
      test <- rh_s %>% as.data.frame(cells=T,xy=T)
      colnames(test)[4:length(colnames(test))] <- time(rh_s) 
      
      df <- test %>% pivot_longer(!c(cell,x,y), names_to="Date", values_to= "rh") %>% mutate(Date=as.Date(as.numeric(Date))) %>% 
        bind_cols(temp_s %>%
                    as.data.frame(cells=T)%>%
                    pivot_longer(!cell, names_to="Date", values_to= "temp") %>% 
                    select(-Date,-cell))%>% 
        bind_cols(pr_s %>%
                    as.data.frame(cells=T)%>%
                    pivot_longer(!cell, names_to="Date", values_to= "prec") %>% 
                    select(-Date,-cell))%>% 
        bind_cols(ws_s %>%
                    as.data.frame(cells=T)%>%
                    pivot_longer(!cell, names_to="Date", values_to= "ws") %>% 
                    select(-Date,-cell)) %>% 
        mutate(long=x,
               lat=y,
               day=day(Date),
               yr=year(Date),
               mon=month(Date)) %>% 
        select(-c(x,y))
      
      
      FWIlist <- list()
      tic()
      message("FWI calculation")
      for(i in unique(df$cell)){
        
        message(paste0(MODEL,"-",SSP,"-",YEAR,"::: cell:",i))
        FWIlist[[i]] <- fwi(df %>% filter(cell==i)) %>% 
          select(LONG,LAT,CELL,DATE,FFMC,DMC,DC,FWI)
        
      }
      toc()
      DC <- bind_rows(FWIlist) %>%
        select(CELL,LONG,LAT,DATE,DC) %>% 
        filter(DATE>= paste0(YEAR,"-01-01")) %>% 
        mutate(colname=paste0("DC_",DATE)) %>% 
        select(-DATE) %>% 
        pivot_wider(id_cols = c(CELL,LONG,LAT),names_from = colname,values_from = "DC") %>% 
        st_as_sf(coords=c("LONG","LAT")) %>% 
        select(-CELL) %>% 
        st_set_crs(crs(rh))
      
      dir.create(paste0("./Initial_attack/weather/clip_clim_meteogrid/",MODEL,"/DC"))  
      
      rasterize(DC, rh[[1]], 
                field=colnames(DC)[1:length(colnames(DC))-1],
                filename=paste0("./Initial_attack/weather/clip_clim_meteogrid/",
                                MODEL,
                                "/DC/DC_",
                                MODEL,
                                "_",SSP,
                                "_",YEAR,"_clip.tif"),overwrite=T)
      message("DC rasterized")
      
      FFMC <- bind_rows(FWIlist) %>%
        select(CELL,LONG,LAT,DATE,FFMC) %>% 
        filter(DATE>= paste0(YEAR,"-01-01")) %>% 
        mutate(colname=paste0("FFMC_",DATE)) %>% 
        select(-DATE) %>% 
        pivot_wider(id_cols = c(CELL,LONG,LAT),names_from = colname,values_from = "FFMC") %>% 
        st_as_sf(coords=c("LONG","LAT")) %>% 
        select(-CELL) %>% 
        st_set_crs(crs(rh))
      
      dir.create(paste0("./Initial_attack/weather/clip_clim_meteogrid/",MODEL,"/FFMC"))  
      
      rasterize(FFMC, rh[[1]], 
                field=colnames(FFMC)[1:length(colnames(FFMC))-1],
                filename=paste0("./Initial_attack/weather/clip_clim_meteogrid/",
                                MODEL,
                                "/FFMC/FFMC_",
                                MODEL,
                                "_",SSP,
                                "_",YEAR,"_clip.tif"),overwrite=T)
      
      message("FFMC rasterized")
      
      
      DMC <- bind_rows(FWIlist) %>%
        select(CELL,LONG,LAT,DATE,DMC) %>% 
        filter(DATE>= paste0(YEAR,"-01-01")) %>% 
        mutate(colname=paste0("DMC_",DATE)) %>% 
        select(-DATE) %>% 
        pivot_wider(id_cols = c(CELL,LONG,LAT),names_from = colname,values_from = "DMC") %>% 
        st_as_sf(coords=c("LONG","LAT")) %>% 
        select(-CELL) %>% 
        st_set_crs(crs(rh))
      
      dir.create(paste0("./Initial_attack/weather/clip_clim_meteogrid/",MODEL,"/DMC"))  
      
      rasterize(DMC, rh[[1]], 
                field=colnames(DMC)[1:length(colnames(DMC))-1],
                filename=paste0("./Initial_attack/weather/clip_clim_meteogrid/",
                                MODEL,
                                "/DMC/DMC_",
                                MODEL,
                                "_",SSP,
                                "_",YEAR,"_clip.tif"),overwrite=T)
      
      message("DMC rasterized")
      
      
      FWI <- bind_rows(FWIlist) %>%
        select(CELL,LONG,LAT,DATE,FWI) %>% 
        filter(DATE>= paste0(YEAR,"-01-01")) %>% 
        mutate(colname=paste0("FWI_",DATE)) %>% 
        select(-DATE) %>% 
        pivot_wider(id_cols = c(CELL,LONG,LAT),names_from = colname,values_from = "FWI") %>% 
        st_as_sf(coords=c("LONG","LAT")) %>% 
        select(-CELL) %>% 
        st_set_crs(crs(rh))
      
      dir.create(paste0("./Initial_attack/weather/clip_clim_meteogrid/",MODEL,"/FWI"))  
      
      rasterize(FWI, rh[[1]], 
                field=colnames(FWI)[1:length(colnames(FWI))-1],
                filename=paste0("./Initial_attack/weather/clip_clim_meteogrid/",
                                MODEL,
                                "/FWI/FWI_",
                                MODEL,
                                "_",SSP,
                                "_",YEAR,"_clip.tif"),overwrite=T)
      
      
      message("FWI rasterized")
      
      rm(list=setdiff(ls(),c("Models","ssp", "rh", "MODEL","SSP","rh","temp","ws","pr","rs")))
      gc()
    }
  }
}




# MERGE -------------------------------------------------------------------

for(MODEL in Models){
  for (SSP in ssp) {
    message(paste0("Starting::: ", MODEL, "-",SSP))
    tic()
    FWI <- rast(paste0("./Initial_attack/weather/clip_clim_meteogrid/",list.files("./Initial_attack/weather/clip_clim_meteogrid/",
                     pattern = ".tif$",
                     recursive = T) %>% .[str_detect(.,SSP)]%>% .[str_detect(.,MODEL)] %>%
      .[str_detect(.,paste(c('FWI'),collapse="|"))]))

    names(FWI) <- paste0("FWI",seq.Date(as.Date("2016-01-01"),as.Date("2100-12-31"),"day"))

    rh <- rast(paste0("./Initial_attack/weather/clip_clim_meteogrid/",rs[1]))
    temp <- rast(paste0("./Initial_attack/weather/clip_clim_meteogrid/",rs[2]))
    pr <- rast(paste0("./Initial_attack/weather/clip_clim_meteogrid/",rs[3]))
    ws <- rast(paste0("./Initial_attack/weather/clip_clim_meteogrid/",rs[4]))
  }
}
getwd()



