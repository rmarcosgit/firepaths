rm(list=ls())

get_fb <- function(f,gestion='no_manag',var=13,n='ROS'){
  
  foo <- suppressMessages(read_delim(f))
  
  foo <- foo[,var]
  foo$Var <- n
  foo$ssp <- unlist(strsplit(f,split = '_',fixed = T))[4]
  foo$manag <- gestion
  foo$incendio <- unlist(strsplit(f,split = '_',fixed = T))[3]
  foo$parcela <- substr(unlist(strsplit(f,split = '_',fixed = T))[5],1,3)
                        
                        # nchar(unlist(strsplit(f,split = '_',fixed = T))[5])-2)
  foo$year <- 2017:2100
  
  return(foo)
  
}

library(tidyverse)

setwd('D:/FIREPATHS/simulaciones/Simulaciones_Marcos/')

plotdata <- read_delim('Archivos_definitivos/plotdata.txt')

# foo <- read_csv(files[1])
g <-'no_manag'#c('bau','adapt','fire_above','no_manag','carbon')


for(i in g){
  
  files <- list.files('fire_behavior/',pattern = paste0(i,'_acces.txt$'), full.names = T)
  
  fb <- lapply(files, function(x) get_fb(f=x,var = 13, n='SurfaceFire.ROS', gestion = i))
  fb.fl <- lapply(files, function(x) get_fb(f=x,var = 15, n='SurfaceFire.FL', gestion = i))
  fb.ci <- lapply(files, function(x) get_fb(f=x,var = 31,n = 'FirePotentials.IC',gestion = i))
  fb.cros <- lapply(files, function(x) get_fb(f=x,var = 23,n = 'CrownFire.ROS_crown',gestion = i))
  fb.cfl <- lapply(files, function(x) get_fb(f=x,var = 26,n = 'CrownFire.FL_crown',gestion = i))
  
  fb.all <- bind_rows(fb)
  names(fb.all) <- c('value','Var','ssp','manag','fire','ID_PAR','year')
  
  fb.fl.all <- bind_rows(fb.fl)
  names(fb.fl.all) <- c('value','Var','ssp','manag','fire','ID_PAR','year')
  
  fb.ci.all <- bind_rows(fb.ci)
  names(fb.ci.all) <- c('value','Var','ssp','manag','fire','ID_PAR','year')
  
  fb.cros.all <- bind_rows(fb.cros)
  names(fb.cros.all) <- c('value','Var','ssp','manag','fire','ID_PAR','year')
  
  fb.cfl.all <- bind_rows(fb.cfl)
  names(fb.cfl.all) <- c('value','Var','ssp','manag','fire','ID_PAR','year')
  
  fire.behavior <- bind_rows(fb.all,fb.fl.all,fb.ci.all,fb.cros.all,fb.cfl.all)
  
  write.csv(fire.behavior,paste0('fire_behavior',i,'.csv'),row.names = F)
  
  
}

#####################
y<-2100
no_manag <- read.csv('fire_behavior_no_manag.csv') %>% filter(year<=y)
carbon <- read.csv('fire_behavior_carbon.csv') %>% filter(year<=y)
adapt <- read.csv('fire_behavior_adapt.csv') %>% filter(year<=y)
bau <- read.csv('fire_behavior_bau.csv') %>% filter(year<=y)
fire <- read.csv('fire_behavior_fire_above.csv') %>% filter(year<=y)
# carbon %>%
#   bind_rows(no_manag,adapt) %>%

manag_col <- c('seagreen','gold3','goldenrod4','tomato3','steelblue3')

fire.behavior <- no_manag %>%
#  bind_rows(carbon,adapt,bau,fire) %>%
  left_join(plotdata) %>%
  filter(value != 'Inf',!Var %in% c('FirePotentials.IC','CrownFire.FL_crown')) %>%
  filter(VEG %in% c('PH')) %>%
  # filter(fire=='Uncastillo') %>%
  mutate(S=ifelse(Severidad=='0,000000000000000','Control','Burned')) %>%
  # group_by(Var,manag,ssp,ID_PAR) %>%
  # mutate(value=(value-min(value))/(max(value)-min(value))) %>%
  # select(c(Var,manag,ssp,year,VEG,value)) %>%
  group_by(Var,manag,ssp,year,VEG,S) %>%
  # summarise(value = mean(value,na.rm=T)) %>% #View()
  summarise(value = quantile(value,.95,na.rm=T)) %>% #View()
  ggplot() +
    geom_smooth(aes(x=year,y=value,color=manag,lty=S),method = 'loess',se = F) +
    # geom_line(aes(x=year,y=value,color=manag)) +
    scale_color_manual(name='', values = manag_col) +
    facet_grid(Var~ssp,scales = 'free_y') +
    # facet_wrap(~ssp) +
    labs(y='', x='') +
    ggthemes::theme_clean() +
    theme(legend.position = 'bottom',
          axis.text.x = element_text(angle=45,hjust = 1))
fire.behavior
ggsave('fb_pn.png',width = 8, height = 4, dpi = 300)

################### Tendencias ########################
library(trend)

t <- no_manag %>%
  na.omit() %>%
  filter(value != 'Inf',value>0) %>%
  # filter(!ID_PAR %in% c('M06','M24','M26')) %>%
  group_by(Var,manag,ssp,fire,ID_PAR) %>%
  arrange(year) %>%
  mutate(value=value/max(value)) %>%
  summarise(Sen = sens.slope(value)$estimate,
            P=sens.slope(value)$p.value)

t %>%
  filter(P<0.05) %>%
  ggplot(aes(y=Sen,x=fire,fill=fire)) +
  geom_boxplot(outlier.shape = NA,alpha=0.8,color='gray20') + 
  # scale_y_continuous(limits = c(-0.2,0.1)) +
  geom_hline(yintercept = 0,lty=2, color='gray60') +
  facet_grid(Var~ssp,scales = 'free_y') +
  scale_fill_manual(name='',values = c('red','green','blue','pink','yellow','purple')) +
  # ggthemes::theme_pander() +
  theme_bw() +
  labs(y='Pendeinte de Sen',x='') +
  theme(legend.position = 'bottom',
        axis.text.x = element_text(angle = 90,hjust = 1),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank())

N <- t %>%
  group_by(Var,manag,ssp,fire) %>%
  # mutate(N=n()) %>%
  # filter(P<0.05) %>%
  summarise(Sen=mean(Sen),N=n())

NS <- t %>%
  group_by(Var,manag,ssp,fire) %>%
  # mutate(N=n()) %>%
  filter(P<0.05) %>%
  summarise(NS=n() )

N %>%
  left_join(NS) %>% View()
