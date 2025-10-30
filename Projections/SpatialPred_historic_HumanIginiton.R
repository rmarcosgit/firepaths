library(tidyverse)
library(terra)
library(sf)
library(lubridate)
library(caret)
library(ROCR)
library(tictoc)

load(paste0("./results/1998-2016/modelos_1998-2016_popdens_GHS.RData"))
rm(list=setdiff(ls(),c("models","aucs")))

r.ref <- rast(list.files("C:/Users/Pere/OneDrive - udl.cat/NoSync/03-Firepaths/Initial_attack/weather/clip_clim_meteogrid/",
                         pattern = "dfmc",
                         recursive = T,
                         full.names = T) %>% .[str_detect(.,"ssp126")]%>% .[str_detect(.,"ACCESS-CM2")])[[1]] %>% 
  project(.,"epsg:3035")

r.ref <- rast(ext(r.ref), res=c(1000,1000),crs="epsg:3035")

# dfmc <- rast("C:/Users/Pere/OneDrive - udl.cat/NoSync/03-Firepaths/Initial_attack/weather/dfmc.nc")
# nams <- seq.Date(as.Date("1989-01-01"),(as.Date("1988-12-31")+nlyr(dfmc)),by="day")
# names(dfmc) <- nams
# dfmc_ <- dfmc[[unlist(str_detect(names(dfmc), paste(c('-06-','-07-','-08-','-09-'),collapse="|")))]]

roads <- rast('Variables/Distance_to_all_roads.tif') %>% 
  project(., 'epsg:3035') %>%  
  resample(.,r.ref)

# dfmc.mean <- app(dfmc_,'median')
dfmc.mean <- rast("C:/Users/Pere/OneDrive - udl.cat/NoSync/03-Firepaths/Initial_attack/weather/dfmc_median.tif") %>% 
  project(., 'epsg:3035') %>% resample(.,r.ref)
# dfmc.mean <- mask(dfmc.mean,roads)


wai <- rast('./Variables/wai1.tif') %>% 
  project(.,'epsg:3035') %>% 
  resample(.,r.ref)

wui <- rast('./Variables/wui1.tif') %>% 
  project(.,'epsg:3035') %>% 
  resample(.,r.ref)

popdens <- rast('./Variables/gpw_v4_population_density_rev11_2010_30_sec.tif') %>% 
  crop(.,r.ref %>% project(.,crs("epsg:4326"))) %>% 
  project(.,"epsg:3035", "near") %>% 
  resample(.,r.ref)


fuels <- rast('./Variables/fuel_map.tif')%>% resample(.,r.ref,"near")
fuels[is.na(fuels)] <- 0
# fuels$fuels <- as.factor(fuels$fuel_map) 
fuels <- fuels$fuels

zone <- rast('./Burnable_Noburnable_Covers_CLC_2018.tif')
# crs(zone) <- 'epsg:25831'
# zone <- project(zone,'epsg:4326')
zone[zone!=1] <- NA
zone <- crop(zone,r.ref)
zone <- resample(zone,r.ref,'near')

r <- c(roads,wai,wui,fuels,dfmc.mean,popdens)
names(r) <- c('roads','wai','wui','fuels',"dfmc","popdens")

plot(r)


for(i in 1:100){
print(i)
p <- predict(r,models[[i]],type="prob",na.rm=T)
pred <- p$Presence*zone

writeRaster(pred,paste0("./results/1998-2016/NatRes/HumanIgnition_Historic_NatRes-population_1km_",i,".tif"))
}

r.ref2 <- rast(ext(r.ref), res=c(250,250),crs="epsg:3035")



r2 <- c(r[[c(1,2,3,5)]] %>% resample(.,r.ref2),r[[c(4,6)]] %>% resample(.,r.ref2,"near"))

for(i in 1:100){
  print(i)
  p <- predict(r2,models[[i]],type="prob",na.rm=T)
  pred <- p$Presence*zone %>% resample(.,r.ref2,"near")
  writeRaster(pred,paste0("./results/1998-2016/HRes/HumanIgnition_Historic_HRes_250m_",i,".tif"))
}

