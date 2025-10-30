rm(list = ls())
#Instalar el paquete ya hecho
# para instalar desde CRAN ver. 2.7.3: install.packages("medfate")
#el paquete requiere tener Rtools instalado ya que utiliza el compilador Rcpp para trabajar con C++
# para instalar la útima versión: install.packages("remotes") y luego remotes::install_github("emf-creaf/medfate", 
#                                                                                           build_opts = c("--no-resave-data", "--no-manual"), 
#                                                                                           build_vignettes = TRUE))
# para instalar meteoland desde CRAN: install.packages("meteoland"). Este paquete es requerido por medfate
# para instalar medfateutils que no esta en CRAN: remotes::install_github("emf-creaf/medfateutils")
# remotes::install_github("emf-creaf/medfateutils@e227e54", force=T, dependencies=F)
#los parametros para especies mediterraneas se encuentran en data("SpParamsMED")
#para visualizarlos View(SpParamsMED) para la descripción de campos data("SpParamsDefinition")
# para instalar "sf" install.packages("sf")
# para instalar "terra" install.packages("terra")
#salvar el work space
# save.image("D:/medfate/wspace.RData")
# Activar las librerías
library(medfate) # <- instalar medfate version 2.9.3, si no el script falla al ejecutar la funcion fb_calc, sub-funcion fireHazard
library(tidyverse)
library(medfateutils) # <- instalar el commit especificado arriba en la instalacion (@e227e54); si no, no carga porque requiere que medfate sea version 4 o superior
library(meteoland)
library(sp)
library(sf)
library(terra)
library(plantecophys)
library(lubridate)
library(foreach)
library(doParallel)


fb_calc <- function(s,fd,meteo.year,fwi.year){
  
  
  forest_step<- fd$ForestStructures[[s]]

  fuel_FCCS <- fuel_FCCS(forest_step, SpParamsMED, cohortFMC = as.numeric(c()),gdd = NA_real_, heightProfileStep = 10, maxHeightProfile = 5000, bulkDensityThreshold = 0.05, depthMode = "crownaverage")

  fireHazard <- fireHazard(fd, SpParamsMED, NULL, FALSE, "days", "max") # <- RH: esta linea da error luego en la funcion foreach ¿? 
  
  dfmc <- FM(meteo.year[(s-1),]$RH,meteo.year[(s-1),]$Temp)
  lfmc <- 771.8 * (fwi.year[(s-1),]$DC)^-0.343
  fire_FCCS <- fire_FCCS(fuel_FCCS, 
                         MliveSI = as.numeric(c(lfmc+30, lfmc, lfmc-30)), 
                         MdeadSI = as.numeric(c(dfmc+4, dfmc+3, dfmc+2, dfmc+1, dfmc)), 
                         slope, windSpeedSI = meteo.year[(s-1),]$WS)
  
  
  return(fire_FCCS)
 }


FM <- function(rh,temp){
  # round(6.8+27.43*exp(-1.05*RHtoVPD(rh,temp)),2) #FM
  round(0.8+20.43*exp(-0.34*RHtoVPD(rh,temp)),2)
}

#establecer el working directory
setwd("path")
#para obtener la información de vegetación
#primero importar los datos según ejemplo necesitamos una tabla de todas las parcelas con las columnas "Plot.Code", "Indv.Ref", "Species", "Diameter.cm" y si es posible "Height.cm"o se puede calcular luego con una ecuación alométrica
#library(readxl)(para importar desde exel)
#poblet_trees <- read_excel('poblet_trees.xls')
library(readxl)
trees <- read_excel("Archivos_definitivos/trees.xlsx")
#Para comprobar nombres de especies en tabla
#table(trees$Species)
#sum(!(trees$Species %in% SpParamsMED$Name))
#Entiendo que hay que replicar código para los matorrales incluyendo altura y porcentaje de cubierta.
shrubs <- read_excel("Archivos_definitivos/shrubs.xlsx")
#table(shrubs$Species)
#sum(!(shrubs$Species %in% SpParamsMED$Name))
#Leer datos de parcelas (formato .txt separado por ; exportado de ArcGIG en texto separador decimal ,) Cuidado porque la altura original estaba en texto y no la leía y hay campos vacíos que ahora al pasarlo a número pone 0

#A PARTIR DE AQUÍ HACER UN CÓDIGO POR INCENDIO ES LA TABLA PLOT DATA(plotdataM.txt) LA QUE DIRIJE EL BUCLE
# Plotdata <- read.table('Archivos_definitivos/plotdataM.txt',header=TRUE,sep=';',dec=",")
Plotdata <- Plotdata %>% filter(!ID_PAR %in% c('M19', 'M27', 'M46', 'R08', 'R11', 'R17', 'R19', 'R23', 'R69', 'T03', 'T04',
                                   'U18', 'V17', 'V18', 'V19', 'V20', 'V27', 'V31' ,'Y09')) %>% filter(VEG %in% c('PH'))

incendios <- read_delim('incendios.txt')
ssp <- c('ssp126','ssp245','ssp370','ssp585')
fwi <- read.table('path_to_fwi',sep=' ',dec = '.')
fwi <- fwi %>% mutate(DATE = as.Date(DATE))

soil.list <- list.files('soil_props/', pattern="__M.*\\.csv$", full.names = T)

#manag <- 'adapt'   # no_manag, adapt, bau, carbon, fire, fire_above | desactivado para iteracion (ver mas adelante)

# #primero asignar argumentos
args <- defaultManagementArguments()
#para cambiar management arguments
args$type <- 'regular'
args$thinningMetric <- 'HB'
args$thinningThreshold <- 22
args$thinningPerc <- 25
args$thinning <- 'below'
args$minThinningInterval <- 20
#En regular
args$finalMeanDBH <- 50
args$finalPerc <- "60-100"

#Control matorral
args$understoryMaximumCover <- 65

#para obtener la parametrización por defecto de la simulación EL modelo avanzado sería Sperry ¿Cuál uso?
control <- defaultControl("Granier")
#para evitar que disminuya el número de matorrales en step 1
control$minimumCohortDensity <-0.05

#empezar_bucle

outdir <- "__Montmajor/"
if (!dir.exists(outdir)) dir.create(outdir)


### NUEVO BUCLE PARA QUE ITERE TODOS LOS TIPOS DE GESTION - PROBAR CUANDO TERMINE "ADAPT" !!!

##-- pruebas parcelas que dan error
manag="no_manag"
ss=1
i=43
#--

for (manag in c("no_manag","adapt","bau","carbon","fire","fire_above")) {
  
  for(ss in c(1,2,3,4)){
    
    for(i in 1:nrow(Plotdata)) {     #CUIDADO, NO OLVIDAR RESETEAR A 1 EL BUCLE!!!!
      
      if (i == 17 & i == 25 & i == 43) {  # <- RH: estas parcelas dan fallo, las obvio en la iteracion y al final vere que ocurre con ellas
        
        parc <- Plotdata[i,]
        
        incendio <- filter(incendios,ID == substr(parc$ID_PAR,1,1))$Name
        
        # for(ss in 2:length(ssp)){
        
        meteo.file <- paste0('path_to_meteo',ssp[ss],'_',incendio,'_acces.txt')
        
        print(meteo.file)
        
        meteo <- read.table(meteo.file,
                            header=TRUE,sep='',dec=".")[-c(1:731),] 
        
        fwi_scenario <- fwi %>% filter(scenario==ssp[ss],ID_INC==incendio,year(DATE)>2016)
        
        row <-parc$ID_PAR
        print(row)
        forest <- emptyforest(ntree=0,nshrub=0)
        
        mapping = c("Species.name" = "Species", "DBH" = "Diameter.cm", "Height" = "Height.cm")
        
        Radio<-subset(Plotdata, ID_PAR==row)$Radio
        print(Radio)
        sampled_area = pi*Radio^2
        print(sampled_area)
        
        forest$treeData <- forest_mapTreeTable(subset(trees, Plot.Code==row),
                                               mapping = mapping, SpParams = SpParamsMED,
                                               plot_size_x = sampled_area)
        #replicar para matorrales
        mapping_shrub = c("Species.name" = "Species", "Height" = "Height.cm" , "Cover" = "Cover")
        forest$shrubData <- forest_mapShrubTable(subset(shrubs, Plot.Code==row),
                                                 mapping = mapping_shrub, SpParams = SpParamsMED,
                                                 plot_size_y = sampled_area)
        #se podrían meter las alturas y coberturas medias de herbáceas por parcela con la siguiente función
        Alt_Herb<-subset(Plotdata, ID_PAR==row)$Alt_Herb
        Cob_Herb<-subset(Plotdata, ID_PAR==row)$Cob_Herb
        forest[["herbCover"]]<-Alt_Herb
        forest[["herbHeight"]]<-Cob_Herb
        
        #para mejorar la velocidad de simulaciones se pueden agrupar individuos (une individuos de clases diamétricas cada 5 cm) 
        forest <- forest_mergeTrees(forest, byDBHclass = TRUE) 
        forest <- forest_mergeShrubs(forest, byHeightclass = TRUE)
        
        
        # #para obtener la información de suelo de Solidgrid en un punto (por ejemplo coger el centro de la parcela) y a un determinada profundidad
        coordx<-subset(Plotdata, ID_PAR==row)$POINT_X
        coordy<-subset(Plotdata, ID_PAR==row)$POINT_Y
        print(coordx)
        print(coordy)
        
        cc = cbind(coordx, coordy)
        
        coords_sf <- st_sfc(st_point(cc), crs = 4326)
        
        soil <- soil(read.csv(soil.list[str_detect(soil.list,row)]))
        elevation<-subset(Plotdata, ID_PAR==row)$Coord_Z
        print(elevation)
        slope<-subset(Plotdata, ID_PAR==row)$Pendiente
        slope_percentage <- subset(Plotdata, ID_PAR==row)$Pend_perc
        print(slope)
        aspect<-subset(Plotdata, ID_PAR==row)$Orientaci
        print(aspect)
        
        
        tryCatch({
        
          if (isTRUE(manag == 'no_manag')) {
            fd <- fordyn(forest, soil, SpParamsMED, meteo, control,
                         coordy, elevation, slope, aspect)
          } else {
            fd <- fordyn(forest, soil, SpParamsMED, meteo, control,
                         latitude = coordy, elevation = elevation,
                         management_function = defaultManagementFunction,
                         management_args = args)
          }
        }, error = function(e){ print(e$message) }
        
        )
        
        
        #añadir para que lo guarde
        write.table(fd$StandSummary, paste0(outdir, "stand_summary/fd_stand_summary_",incendio,'_',ssp[ss],'_',row,'_',manag,".txt"), row.names = FALSE)
        #Otras funciones de interés
        # write.table(fd$TreeTable, paste0(outdir, "trees/fd_treetable_",incendio,'_',ssp[ss],'_',row,'_',manag,".txt"), row.names = FALSE)
        # write.table(fd$DeadTreeTable, paste0(outdir, "dead_trees/fd_Deadtreetable_",incendio,'_',ssp[ss],'_',row,'_',manag,".txt"), row.names = FALSE)
        # write.table(fd$SpeciesSummary, paste0(outdir, "species/fd_SpeciesSummary_",incendio,'_',ssp[ss],'_',row,'_',manag,".txt"), row.names = FALSE)
        #Para sacar gráficas de evolución
        #plot(fd, type="StandBasalArea")
        
        
        fwi.year <- fwi_scenario %>%
          mutate(Year=year(DATE)) %>%
          group_by(Year) %>%
          summarise(DC=quantile(DC,.95))
        
        meteo.year <- meteo %>%
          mutate(Year=year(as.Date(rownames(meteo)))) %>%
          group_by(Year) %>%
          summarise(Temp = quantile(MaxTemperature,.95),
                    RH = quantile(MinRelativeHumidity,0.05),
                    WS = quantile(WindSpeed,.95))
        
        cores=detectCores()
        cl <- makeCluster(cores[1]-1) #not to overload your computer
        registerDoParallel(cl)
        
        #length(fd$ForestStructures)
        fire_behavior <- foreach(s=2:length(fd$ForestStructures),
                                 .combine="rbind",
                                 .packages = c("tidyverse", "medfate", "plantecophys")) %dopar% { 
                                   fb_calc(s,fd,meteo.year,fwi.year)
                                 }
        
        stopCluster(cl)
        
        
        fb <- as.data.frame(t(unlist(fire_behavior[1,])))
        
        
        for(r in 2:nrow(fire_behavior)){
          
          fb[r,] <- as.data.frame(t(unlist(fire_behavior[r,])))
          
          
        }
        
        
        write.csv(fb,paste0(outdir, 'fire_behavior/firebehavior_',incendio,'_',ssp[ss],'_',row,'_',manag,'_acces.txt'),row.names = F)
        
        rm(fd)
        rm(fire_behavior)
        gc()
        
      }
      
    }
      
  }
}

