library(tidyverse)
library(terra)
library(sf)
library(lubridate)
library(caret)
library(ROCR)

setwd('D:/FIREPATHS/human_ignition/')

####################### READ AND PREPARE DATA ##########################

fd.abs <- list.files(pattern='_fire_')
nfd.abs <- list.files(pattern='_nofire_')

fires <- st_transform(read_sf('D:/FIREPATHS/Initial_attack/fires_meteo_IA_1998-2016.shp'),4326) %>%
  filter(IDGRUPOCAU %in% c(2,3,4,5),BA>1)

dfmc <- rast('../dfmc.nc')
# dfmc_ <- as.rast(dfmc)
names(dfmc) <- 1:length(names(dfmc)) + as.Date('1988-1-1')

dfmc_ <- dfmc[[str_detect(names(dfmc), c('-06-','-07-','-08-','-09-'))]]

roads <- rast('Variables/Distance_to_all_roads.tif')
roads <- project(roads, 'epsg:4326')

dfmc.mean <- app(dfmc_,'median')
# dfmc.mean <- mask(dfmc.mean,roads)
dfmc.mean <- resample(dfmc.mean,roads)

wai <- rast('Variables/wai1.tif')
wai <- project(wai,'epsg:4326')
wai <- resample(wai,roads)

wui <- rast('Variables/wui1.tif')
wui <- project(wui,'epsg:4326')
wui <- resample(wui,roads)

popdens <- rast('Variables/GHS_POP_E2020_GLOBE_R2023A_4326_3ss_V1_0.tif')
popdens <- crop(popdens,roads)
popdens <- resample(popdens,roads)
popdens <- mask(popdens,roads)

fuels <- rast('Variables/fuel_map.tif')
fuels <- project(fuels, 'epsg:4326','near')
fuels <- resample(fuels,roads,'near')
fuels[is.na(fuels)] <- 0
fuels$fuels <- as.factor(fuels$fuel_map)
fuels <- fuels$fuels

zone <- rast('D:/FIREPATHS/human_ignition/Burnable_Noburnable_Covers_CLC_2018.tif')
# crs(zone) <- 'epsg:25831'
zone <- project(zone,'epsg:4326')
zone[zone!=1] <- NA
zone <- crop(zone,roads)
zone <- resample(zone,roads,'ngb')

fires <- fires %>%
  mutate(x=st_coordinates(fires)[,1],
         y=st_coordinates(fires)[,2],
         Date=DETECCION) %>%
  dplyr::select(x,y,Date,dfmc) %>%
  st_drop_geometry() %>%
  mutate(Vdep = 'Presence')

####################### SAMPLING AND MODELING #########################

models <- list()
aucs <- list()
importance <- list()

set.seed(100)

c <- 0

for(n in 1:10){

  for(i in 1:10){
    
    c <- c+1
    
    print(paste0('Model: ',c))
    
    absence.fd <- read_csv(fd.abs[[i]]) %>%
      sample_n(floor(nrow(fires)/2)) %>%
      mutate(Vdep = 'Absence')
    
    absence.nfd <- read_csv(nfd.abs[[i]]) %>%
      sample_n(floor(nrow(fires)/2)) %>%
      mutate(Vdep = 'Absence')
    
    data.all <- bind_rows(fires,absence.fd,absence.nfd)
    # 
    # data.all %>%
    #   group_by(Vdep) %>%
    #   summarise(mean(dfmc))
    # 
    # data.all %>%
    #   mutate(Month = month(Date),Year=year(Date)) %>%
    #   ggplot() +
    #     geom_boxplot(aes(x=Vdep,y=dfmc)) +
    #     facet_wrap(~Month, ncol = 3) +
    #     theme_minimal()
    
    r <- c(wai,wui,roads,popdens,fuels)
    names(r) <- c('wai','wui','roads','popdens','fuels')
    
    vindep <- terra::extract(r,data.all[,c(1,2)])
    names(vindep) <- c('ID','wai','wui','roads','popdens','fuels')
    
    data.model <- bind_cols(data.all[c(4:5)],vindep[,-1]) %>% na.omit()
    # data.model$fuels <- as.factor(data.model$fuels)
    
    # data.model %>%
    #   group_by(Vdep) %>%
    #   summarise(n())
    # 
    # cor(data.model[-2])
    
    training <- data.model %>% 
      group_by(Vdep) %>%
      do(sample_frac(.,.7))
    
    test <- anti_join(data.model, training) 
    tunegrid <- expand.grid(.mtry = c(2,3,4))
    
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
                      pred.var='popdens',
                      # pred.var='FM',
                      plot = TRUE,
                      rug = TRUE,
                      which.class = 'Presence', prob = T,
                      plot.engine = "ggplot2") +
      # scale_y_continuous(limits = c(0,0.5)) +
      theme_light() +
      theme(panel.grid.minor = element_blank())
    pd
    # 
    r <- c(wai,wui,roads,popdens,dfmc.mean,fuels)
    names(r) <- c('wai','wui','roads','popdens','dfmc','fuels')
    # plot(r)
    
    pred <- predict(r,models[[c]],type='prob',na.rm=TRUE)
    pred_ <- pred$Presence*zone
    # 
    # ggplot() +
    #   geom_spatraster(data = pred_) +
    #   scale_fill_whitebox_c(
    #     palette = "muted",direction = 1) +
    #   theme_minimal()

    writeRaster(pred_,paste0('D:/FIREPATHS/human_ignition/results/1998-2016/popdens_GHS/model_',c,'.tif'))
    
  }
}

summary(unlist(aucs))
