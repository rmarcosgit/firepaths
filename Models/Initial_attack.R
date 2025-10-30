library(tidyverse)
library(terra)
library(sf)
library(lubridate)
library(caret)
library(ROCR)

setwd('D:/FIREPATHS/Initial_attack/')

dfmc_ <- dfmc[[str_detect(names(dfmc), c('-06-','-07-','-08-','-09-'))]]
ws_ <- ws[[str_detect(names(i10), c('-06-','-07-','-08-','-09-'))]]

fires <- st_transform(read_sf('D:/FIREPATHS/Initial_attack/fires_meteo_IA_1998-2016.shp'),4326)

nfires <- fires %>%
  mutate(Date=DETECCION) %>%
  group_by(Date) %>%
  summarise(N=n()) %>%
  st_drop_geometry() %>%
  mutate(N=ifelse(is.na(N),0,N))

nfires2 <- fires %>%
  mutate(Date=DETECCION) %>%
  group_by(Date) %>%
  summarise(N2=n()) %>%
  st_drop_geometry() %>%
  mutate(N2=ifelse(is.na(N2),0,N2),
         Date=Date+1) 
  
nfires <- nfires %>%
  left_join(nfires2) %>%
  mutate(N2=ifelse(is.na(N2),0,N2),
         NF=N+N2) 

fires <- fires %>%
  mutate(x=st_coordinates(fires)[,1],
         y=st_coordinates(fires)[,2],
         Date=DETECCION) %>%
  mutate(Vdep = ifelse(BA<10,'Success','Failure')) %>%
  filter(BA<10 | BA>50) %>%
  dplyr::select(x,y,Vdep,Date,dfmc,ws) %>%
  st_drop_geometry() %>%
  left_join(nfires) 

viewRoad <- rast('variables/Viewshed_roads.tif')
viewTown <- rast('variables/Viewshed_towns.tif')

distRoad <- rast('variables/Access_Road.tif')
distRoad <- resample(distRoad,viewRoad)

distPath <- rast('variables/Cost_Distance_Pahts.tif')
distPath <- resample(distPath,viewRoad)

distTrack <- rast('variables/Cost_Distance_Tracks.tif')
distTrack <- resample(distTrack,viewRoad)

distAir <- rast('variables/Heliport_Distance.tif')
distAir <- resample(distAir,viewRoad)

vegHei <- rast('variables/Vegetation_height.tif')
vegHei <- resample(vegHei,viewRoad)

r <- c(viewRoad,viewTown,distRoad,distTrack,distPath,distAir,vegHei)
r <- project(r,'epsg:4326')
names(r) <- c('viewRoad','viewTown','distRoad','distPath','distTrack','distAir','vegHeight')

dfmc.mean <- app(dfmc_,'median')
dfmc.mean <- crop(dfmc.mean,r)
dfmc.mean <- resample(dfmc.mean,r)

ws.mean <- app(ws_,'median')
ws.mean <- crop(ws.mean,r)
ws.mean <- resample(ws.mean,r)

zone <- rast('D:/FIREPATHS/human_ignition/Burnable_Noburnable_Covers_CLC_2018.tif')
# crs(zone) <- 'epsg:25831'
zone <- project(zone,'epsg:4326')
zone[zone!=1] <- NA
zone <- crop(zone,r)
zone <- resample(zone,r,'ngb')

####################### SAMPLING AND MODELING #########################
vindep <- terra::extract(r,fires[,c(1,2)])
# names(vindep) <- c('ID','viewRoad','viewTown','distRoad','distPath','distTrack','distAir','vegHeight')

data.model <- bind_cols(fires[c(3,5:6,9)],vindep[,-1]) %>% na.omit()
data.model$Vdep <- as.factor(data.model$Vdep)

models <- list()
aucs <- list()
importance <- list()

set.seed(100)

for(c in 1:100){
  
  # print(paste0('Model: ',c))
  
  # data.model %>%
  #   group_by(Vdep) %>%
  #   summarise(n())
  # 
  # cor(data.model[-2])
  
  training <- data.model %>% 
    group_by(Vdep) %>%
    do(sample_frac(.,.7))
  
  test <- anti_join(data.model, training) 
  tunegrid <- expand.grid(.mtry = c(2:6))
  
  control <- trainControl(method = "repeatedcv",
                          number = 5,
                          repeats = 3,
                          # search='grid',
                          classProbs = TRUE,
                          summaryFunction = twoClassSummary,
                          allowParallel = TRUE)
  
  #create tunegrid with 15 values from 1:15 for mtry to tunning model. Our train function will change number of entry variable at each split according to tunegrid. 
  models[[c]] <- train(Vdep~., 
                       data = training,
                       method = 'rf',
                       # family = 'binomial',
                       trControl = control,
                       tuneGrid = tunegrid,
                       # method = "svmLinear",
                       # preProcess = c("center","scale"), 
                       tuneLength = 10,
                       verbose = FALSE)
  
  importance[[c]] <- varImp(models[[c]])
  # randomForest::varImpPlot(model$finalModel)
  
  p <- predict(models[[c]], test, type = "prob")
  
  pred_ROCR <- prediction(p[,2],test$Vdep)
  # roc_ROCR <- performance(pred_ROCR, measure = "tpr", x.measure = "fpr")
  # plot(roc_ROCR, main = "ROC curve", colorize = T)
  # abline(a = 0, b = 1)
  auc_ROCR <- performance(pred_ROCR, measure = "auc")
  aucs[[c]] <- auc_ROCR@y.values[[1]]
  
  # print(aucs)
  # 
  pd <- pdp::partial(models[[c]],
                     # pred.var='distXarxa_viaria',
                     # pred.var='distAllotjaments',
                     pred.var='distRoad',
                     # pred.var='FM',
                     plot = TRUE,
                     rug = TRUE,
                     which.class = 'Success', prob = T,
                     plot.engine = "ggplot2") +
    # scale_y_continuous(limits = c(0,0.5)) +
    theme_light() +
    theme(panel.grid.minor = element_blank())
  pd
  
  
  r2 <- c(r,dfmc.mean,ws.mean)
  names(r2) <- c('viewRoad','viewTown','distRoad','distPath','distTrack','distAir','vegHeight','dfmc','ws')
  r2$NF <- 2
  # # plot(r)

  # r.df <- as.data.frame(r2,xy=T)

  # pred <- predict(model,as.matrix(r.df),type='prob',na.rm=T)
  pred <- terra::predict(r2,models[[c]],type='prob',na.rm=T)
  pred_ <- pred$Success*zone
  #
  # # ggplot() +
  # #   geom_spatraster(data = pred_) +
  # #   scale_fill_whitebox_c(
  # #     palette = "muted",direction = 1) +
  # #   theme_minimal()
  #
  writeRaster(pred_,paste0('D:/FIREPATHS/Initial_attack/results/1998-2016/25ha/model_ia_',c,'.tif'),overwrite=T)
  print(paste0('Model: ',c,' AUC: ',aucs[[c]]))

}

summary(unlist(aucs))
importance[[c]]
