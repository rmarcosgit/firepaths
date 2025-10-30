rm(list=ls())

library(tools)

get_ba <- function(f,gestion=g,var=7,n='Basal_area'){
  
  foo <- read.table(f,sep=' ',dec='.',header=T) %>% as.data.frame()
  
  f <- file_path_sans_ext(basename(f))
  foo <- foo[-1,var] %>% as.data.frame()
  foo$Var <- n
  foo$ssp <- unlist(strsplit(f,split = '_',fixed = T))[2]
  foo$manag <- gestion
  foo$incendio <- unlist(strsplit(f,split = '_',fixed = T))[1]
  foo$parcela <- unlist(strsplit(f,split = '_',fixed = T))[3]
  
  # nchar(unlist(strsplit(f,split = '_',fixed = T))[5])-2)
  foo$year <- 2015:2100
  
  return(foo)
  
}

library(tidyverse)

# setwd('D:/FIREPATHS/simulaciones/Simulaciones_Marcos/')
setwd('C:/Users/rmarc/OneDrive - unizar.es/FIREPATHS/simulaciones/Simulaciones_IFN4/FD_09-04-24/FD_PH/')

files <- list.files('stand_summary/', full.names = T)
# plotdata <- read_delim('Archivos_definitivos/plotdata.txt')

# foo <- read.table(files[1],sep=' ',dec='.',header=T)
g <- 'no_manag'

# get_ba(f=files[1],var = 7, n='Basal_area', gestion = g)

ba <- lapply(files, function(x) get_ba(f=x, gestion = g,var=12,n='Shrub_cover'))

ba.all <- bind_rows(ba)
names(ba.all) <- c('value','Var','ssp','manag','fire','ID_PAR','year')

# write.csv(ba.all,paste0('shrub_cover_',g,'.csv'),row.names = F)
# 
# 
# no_manag <- read.csv('shrub_cover_no_manag.csv')
# carbon <- read.csv('shrub_cover_carbon.csv')
# adapt <- read.csv('shrub_cover_adapt.csv')
# 
# no_manag %>%
ba.all %>%
  # bind_rows(no_manag,adapt) %>%
  # fire.behavior[is.infinite(fire.behavior)] <- N
  # no_manag %>%
  # left_join(plotdata) %>%
  # filter(value != 'Inf') %>%
  # filter(VEG=='PN') %>%
  # group_by(Var,manag,ssp,fire,ID_PAR) %>%
  # mutate(value=value/max(value)) %>%
  group_by(Var,manag,ssp,year,fire) %>%
  summarise(value = median(value,na.rm=T)) %>% #View()
  # mutate(Burned = ifelse(Severidad=='0,000000000000000','Control','Burned')) %>%
  # filter(Var=='ROS') %>%
  ggplot() +
  geom_line(aes(x=year,y=value,color=manag)) +
  # geom_smooth(aes(x=year,y=value,color=manag),method = 'gam',se = F) +
  # geom_line(aes(x=year,y=value,color=fire)) +
  # facet_grid(ssp~fire) +
  facet_grid(fire~ssp) +
  # geom_hline(yintercept = c(3.4,6.7),lty=2) +
  ggthemes::theme_few()
