rm(list = ls())

library(medfate)
library(tidyverse)
library(medfateutils)
library(meteoland)
library(sp)
library(sf)
library(terra)
library(plantecophys)
library(lubridate)
library(foreach)
library(doParallel)

# setwd("C:/Users/72499900J/unizar.es/Marcos Rodrigues Mimbrero - FIREPATHS/simulaciones/Simulaciones_Marcos/")
setwd("C:/Users/usuario/OneDrive - unizar.es/FIREPATHS/simulaciones/Simulaciones_Marcos/")

#A PARTIR DE AQUÍ HACER UN CÓDIGO POR INCENDIO ES LA TABLA PLOT DATA(plotdataM.txt) LA QUE DIRIJE EL BUCLE
Plotdata <- read.table('Archivos_definitivos/plotdataM.txt',header=TRUE,sep=';',dec=",")
#Plotdata <- Plotdata %>% filter(!ID_PAR %in% c('M19', 'M27', 'M46', 'R08', 'R11', 'R17', 'R19', 'R23', 'R69', 'T03', 'T04', 
#                                               'U18', 'V17', 'V18', 'V19', 'V20', 'V27', 'V31' ,'Y09')) #%>% filter(VEG=='PH')

for(i in 1:nrow(Plotdata)) { 
  
  print(i)
  
  parc <- Plotdata[i,]
  row <-parc$ID_PAR
  
  #para obtener la información de suelo de Solidgrid en un punto (por ejemplo coger el centro de la parcela) y a un determinada profundidad
  coordx<-subset(Plotdata, ID_PAR==row)$POINT_X
  coordy<-subset(Plotdata, ID_PAR==row)$POINT_Y
  print(coordx)
  print(coordy)
  
  cc = cbind(coordx, coordy)
  
  coords_sf <- st_sfc(st_point(cc), crs = 4326)
  # soil_props <- NA

  print('Getting soil parameters from soilgrids')
  soil_props <-soilgridsParams(coords_sf, widths = c(300, 700, 1000, 2000))

  write.csv(soil_props,paste0('soil_props/soil_props__',row,'.csv'))  
  
  Sys.sleep(10)
}
