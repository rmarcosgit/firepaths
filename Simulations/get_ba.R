rm(list=ls())

get_ba <- function(f,gestion=g,var=7,n='Basal_area'){
  
  foo <- read.table(f,sep=' ',dec='.',header=T) %>% as.data.frame()
  
  foo <- foo[-1,var] %>% as.data.frame()
  foo$Var <- n
  foo$ssp <- unlist(strsplit(f,split = '_',fixed = T))[6]
  foo$manag <- gestion
  foo$incendio <- unlist(strsplit(f,split = '_',fixed = T))[5]
  foo$parcela <- substr(unlist(strsplit(f,split = '_',fixed = T))[7],1,3)
  
  # nchar(unlist(strsplit(f,split = '_',fixed = T))[5])-2)
  foo$year <- 2017:2100
  
  return(foo)
  
}

library(tidyverse)

setwd('C:/Users/Usuario/OneDrive - unizar.es/FIREPATHS/simulaciones/Simulaciones_Marcos/_Montmajor/')
# setwd('C:/Data/FIREPATHS/simulaciones/__Montmajor/')

# foo <- read_delim(files[1])
g <-  c('bau','adapt','fire','no_manag','carbon')#'bau'

files <- list.files('stand_summary/',
                    # pattern = '*carbon*', 
                    full.names = T)
plotdata <- read_delim('../Archivos_definitivos/plotdata_corregido.txt')

# foo <- read.table(files[1],sep=' ',dec='.',header=T)
# g <- 'carbon'

# get_ba(f=files[1],var = 7, n='Basal_area', gestion = g)

for(i in g){
  
  files <- list.files('stand_summary/',pattern = paste0(i), full.names = T)
  
  sc <- lapply(files, function(x) get_ba(f=x,var = 12, n='Shrub_cover', gestion = i))
  sc_cut <- lapply(files, function(x) get_ba(f=x,var = 16, n='Shrub_cover_cut', gestion = i))
  sc_dead <- lapply(files, function(x) get_ba(f=x,var = 14, n='Shrub_cover_dead', gestion = i))
  
  ba_alive <- lapply(files, function(x) get_ba(f=x,var = 7, n='BA_alive', gestion = i))
  ba_dead <- lapply(files, function(x) get_ba(f=x,var = 13, n='BA_dead', gestion = i))
  ba_cut <- lapply(files, function(x) get_ba(f=x,var = 15, n='BA_cut', gestion = i))
  
  hb <- lapply(files, function(x) get_ba(f=x,var = 11, n='HB', gestion = i))
  
  ba_alive_all <- bind_rows(ba_alive)
  names(ba_alive_all) <- c('value','Var','ssp','manag','fire','ID_PAR','year')
  
  ba_dead_all <- bind_rows(ba_dead)
  names(ba_dead_all) <- c('value','Var','ssp','manag','fire','ID_PAR','year')
  
  sc <- bind_rows(sc)
  names(sc) <- c('value','Var','ssp','manag','fire','ID_PAR','year')
  
  sc_dead <- bind_rows(sc_dead)
  names(sc_dead) <- c('value','Var','ssp','manag','fire','ID_PAR','year')
  
  hb <- bind_rows(hb)
  names(hb) <- c('value','Var','ssp','manag','fire','ID_PAR','year')
  
  sc_cut <- bind_rows(sc_cut)
  names(sc_cut) <- c('value','Var','ssp','manag','fire','ID_PAR','year')
  
  ba_cut <- bind_rows(ba_cut)
  names(ba_cut) <- c('value','Var','ssp','manag','fire','ID_PAR','year')
  
  stand <- bind_rows(sc,sc_dead,hb,ba_dead_all,ba_alive_all,sc_cut,ba_cut)
  
  write.csv(stand,paste0('stand_',i,'_Montmajor.csv'),row.names = F)
  
  
}

no_manag <- read.csv('stand_no_manag_Montmajor.csv') %>% filter(year<=2090)
carbon <- read.csv('stand_carbon_Montmajor.csv') %>% filter(year<=2090)
adapt <- read.csv('stand_adapt_Montmajor.csv') %>% filter(year<=2090)
bau <- read.csv('stand_bau_Montmajor.csv') %>% filter(year<=2090)
fire <- read.csv('stand_fire_Montmajor.csv') %>% filter(year<=2090)

manag_col <- c('seagreen','gold3','goldenrod4','tomato3','steelblue3')

p.ba.alive <- carbon %>%
  bind_rows(no_manag,adapt,bau,fire) %>%
  left_join(plotdata) %>%
  filter(value != 'Inf') %>%
  filter(Var=='BA_alive') %>%
  filter(VEG %in% c('PN','PH')) %>% #View()
  mutate(S=ifelse(Severidad==0,'Control','Burned')) %>%
  # select(c(Var,manag,ssp,year,VEG,value)) %>%
  group_by(Var,manag,ssp,year,VEG,S) %>%
  summarise(value = median(value,na.rm=T)) %>% #View()
  ggplot() +
    # geom_line(aes(x=year,y=value,color=manag,fill=manag)) +
    geom_smooth(aes(x=year,y=value,color=manag,lty=S),method = 'loess',se = F) +
    scale_color_manual(name='', values = manag_col) +
    scale_fill_manual(name='', values = manag_col) +
    facet_grid(VEG~ssp) +
    # facet_wrap(~ssp) +
    labs(y='Basal area alive', x='') +
    ggthemes::theme_clean() +
    theme(legend.position = 'bottom',
          axis.text.x = element_text(angle=45,hjust = 1))
p.ba.alive
ggsave('ba_alive.png',width = 7, height = 4, dpi = 300)

p.ba.dead <- carbon %>%
  bind_rows(no_manag,adapt,bau,fire) %>%
  left_join(plotdata) %>%
  filter(value != 'Inf') %>%
  filter(Var=='BA_dead') %>%
  filter(VEG %in% c('PN','PH')) %>%
  mutate(S=ifelse(Severidad=='0,000000000000000','Control','Burned')) %>%
  # select(c(Var,manag,ssp,year,VEG,value)) %>%
  group_by(Var,manag,ssp,year,VEG,S) %>%
  summarise(value = median(value,na.rm=T)) %>% #View()
  ggplot() +
  # geom_line(aes(x=year,y=value,color=manag,fill=manag)) +
  geom_smooth(aes(x=year,y=value,color=manag,lty=S),method = 'loess',se = F) +
  scale_color_manual(name='', values = manag_col) +
  facet_grid(VEG~ssp) +
  # facet_wrap(~ssp) +
  labs(y='Basal area dead', x='') +
  ggthemes::theme_clean() +
  theme(legend.position = 'bottom',
        axis.text.x = element_text(angle=45,hjust = 1))
p.ba.dead
ggsave('ba_dead.png',width = 7, height = 4, dpi = 300)

p.ba.cut <- carbon %>%
  bind_rows(no_manag,adapt,bau,fire) %>%
  left_join(plotdata) %>%
  filter(value != 'Inf') %>%
  filter(Var=='BA_cut') %>%
  filter(VEG %in% c('PN','PH')) %>%
  mutate(S=ifelse(Severidad==0,'Control','Burned')) %>%
  # select(c(Var,manag,ssp,year,VEG,value)) %>%
  group_by(Var,manag,ssp,year,VEG,S) %>%
  summarise(value = sum(value,na.rm=T)) %>% #View()
  # mutate(Burned = ifelse(Severidad=='0,000000000000000','Control','Burned')) %>%
  # filter(Var=='ROS') %>%
  ggplot() +
  geom_smooth(aes(x=year,y=value,color=manag,lty=S),method = 'loess',se = F) +
  scale_color_manual(name='', values = manag_col) +
  facet_grid(VEG~ssp) +
  # facet_wrap(~ssp) +
  labs(y='Basal area cut', x='') +
  ggthemes::theme_clean() +
  theme(legend.position = 'bottom',
        axis.text.x = element_text(angle=45,hjust = 1))
p.ba.cut
ggsave('ba_cut.png',width = 7, height = 4, dpi = 300)


p.shrub.cover <- carbon %>%
  bind_rows(no_manag,adapt,bau,fire) %>%
  left_join(plotdata) %>%
  filter(value != 'Inf') %>%
  filter(Var=='Shrub_cover') %>%
  filter(VEG %in% c('PN','PH')) %>%
  mutate(S=ifelse(Severidad==0,'Control','Burned')) %>%
  # select(c(Var,manag,ssp,year,VEG,value)) %>%
  group_by(Var,manag,ssp,year,VEG,S) %>%
  summarise(value = median(value,na.rm=T)) %>% #View()
  ggplot() +
  geom_smooth(aes(x=year,y=value,color=manag,lty=S),method = 'loess',se = F) +
  scale_color_manual(name='', values = manag_col) +
  facet_grid(VEG~ssp) +
  # facet_wrap(~ssp) +
  labs(y='Shrub cover', x='') +
  ggthemes::theme_clean() +
  theme(legend.position = 'bottom',
        axis.text.x = element_text(angle=45,hjust = 1))
p.shrub.cover
ggsave('shrub_cover.png',width = 7, height = 4, dpi = 300)


p.shrub.cover.dead <- carbon %>%
  bind_rows(no_manag,adapt,bau,fire) %>%
  left_join(plotdata) %>%
  filter(value != 'Inf') %>%
  filter(year>=2030) %>%
  filter(Var=='Shrub_cover_dead') %>%
  filter(VEG %in% c('PN')) %>%
  filter(fire %in% c('Requena','Montmajor')) %>%
  mutate(S=ifelse(Tipo=='Control','Control','Burned')) %>%
  mutate(value=ifelse(value>100,100,value)) %>%
  mutate(year = year - year %% 10) %>%
  # select(c(Var,manag,ssp,year,VEG,value)) %>%
  group_by(fire,Var,manag,ssp,year,S) %>%
  summarise(value = mean(value,na.rm=T)) %>% #View()
  # summarise(value = quantile(value,.9,na.rm=T)) %>% #View()
  # mutate(Burned = ifelse(Severidad=='0,000000000000000','Control','Burned')) %>%
  # filter(Var=='ROS') %>%
  ggplot(aes(x=year,y=value,color=manag,linetype =S)) +
  # geom_smooth(aes(x=year,y=value,color=manag,lty=S),method = 'loess',se = F) +
  geom_line() +
  geom_point() +
  scale_color_manual(name='', values = manag_col) +
  facet_grid(fire~ssp) +
  # facet_wrap(~ssp) +
  labs(y='Shrub cover dead', x='') +
  ggthemes::theme_clean() +
  theme(legend.position = 'bottom',
        axis.text.x = element_text(angle=45,hjust = 1))
p.shrub.cover.dead
ggsave('shrub_cover_dead.png',width = 7, height = 4, dpi = 300)

p.shrub.cut <- carbon %>%
  bind_rows(no_manag,adapt,bau,fire) %>%
  left_join(plotdata) %>%
  filter(value != 'Inf') %>%
  filter(Var=='Shrub_cover_cut') %>%
  filter(VEG %in% c('PN','PH')) %>%
  group_by(Var,manag,ssp,year,VEG) %>%
  summarise(value = median(value,na.rm=T)) %>% #View()
  # mutate(Burned = ifelse(Severidad=='0,000000000000000','Control','Burned')) %>%
  # filter(Var=='ROS') %>%
  ggplot() +
  geom_smooth(aes(x=year,y=value,color=manag),method = 'loess',se = F) +
  scale_color_manual(name='', values = manag_col) +
  facet_grid(VEG~ssp) +
  # facet_wrap(~ssp) +
  labs(y='Shrub cover cut', x='') +
  ggthemes::theme_clean() +
  theme(legend.position = 'bottom',
        axis.text.x = element_text(angle=45,hjust = 1))
p.shrub.cut
ggsave('shrub_cover_cut.png',width = 7, height = 4, dpi = 300)


p.shrub.cut.n <- carbon %>%
  bind_rows(no_manag,adapt,bau,fire) %>%
  left_join(plotdata) %>%
  filter(value != 'Inf') %>%
  filter(Var=='Shrub_cover_cut') %>%
  filter(VEG %in% c('PN','PH')) %>%
  mutate(value = ifelse(value>0,1,0)) %>%
  group_by(Var,manag,ssp,year,VEG) %>%
  summarise(value = sum(value,na.rm=T)) %>% #View()
  ggplot() +
    # geom_smooth(aes(x=year,y=value,color=manag),method = 'loess',se = F) +
    geom_path(aes(x=year,y=value,color=manag,fill=manag,group=manag)) +
    # geom_point() +
    scale_color_manual(name='', values = manag_col) +
    scale_fill_manual(name='', values = manag_col) +
    facet_grid(VEG~ssp) +
    # facet_wrap(~ssp) +
    labs(y='Shrub cover cut', x='') +
    ggthemes::theme_clean() +
    theme(legend.position = 'bottom',
          axis.text.x = element_text(angle=45,hjust = 1))

p.shrub.cut.n

p.hb <- carbon %>%
  bind_rows(no_manag,adapt,bau,fire) %>%
  left_join(plotdata) %>%
  filter(value != 'Inf') %>%
  filter(Var=='HB') %>%
  filter(VEG %in% c('PN','PH')) %>%
  mutate(S=ifelse(Severidad=='0,000000000000000','Control','Burned')) %>%
  # select(c(Var,manag,ssp,year,VEG,value)) %>%
  group_by(Var,manag,ssp,year,VEG,S) %>%
  summarise(value = median(value,na.rm=T)) %>% #View()
  ggplot() +
  geom_smooth(aes(x=year,y=value,color=manag,lty=S),method = 'loess',se = F) +
  scale_color_manual(name='', values = manag_col) +
  facet_grid(VEG~ssp) +
  # facet_wrap(~ssp) +
  labs(y='Hart-Becking index', x='') +
  ggthemes::theme_clean() +
  theme(legend.position = 'bottom',
        axis.text.x = element_text(angle=45,hjust = 1))
p.hb
ggsave('hart_becking.png',width = 7, height = 4, dpi = 300)



#################
rm(list = ls())
no_manag <- read.csv('stand_no_manag_updated.csv') %>% filter(year<=2090)
carbon <- read.csv('stand_carbon_updated.csv') %>% filter(year<=2090)
adapt <- read.csv('stand_adapt_updated.csv') %>% filter(year<=2090)
bau <- read.csv('stand_bau_updated.csv') %>% filter(year<=2090)
fire <- read.csv('stand_fire_updated.csv') %>% filter(year<=2090)

recovered <- c('M32','M33','M34','M35','M36','M37','M38','M39','M40','M43','M45','M46','R25','R55','U20','U21','U22','V27','V32','V33',
'Y11','M10','R43','R48','R52','R59','R98','U06','U13','V02','V35','Y13','Y23')

mm <- carbon %>%
  bind_rows(adapt,bau,fire) %>%
  left_join(plotdata) %>%
  filter(value != 'Inf') %>%
  filter(Var=='BA_cut') %>%
  filter(VEG %in% c('PN','PH')) %>%
  filter(VEG == 'PN' & fire =='Montmajor')

ba.n <- carbon %>%
  bind_rows(adapt,bau,fire) %>%
  right_join(plotdata) %>%
  filter(value != 'Inf') %>%
  filter(Var=='BA_cut') %>%
  filter(VEG %in% c('PN','PH')) %>%
  filter(VEG == 'PH' & fire !='Montmajor') %>%
  filter(!ID_PAR %in% recovered) %>%
  bind_rows(mm) %>%
  mutate(N = ifelse(value>0,1,0)) %>%
  mutate(decade = year - year %% 10) %>%
  mutate(S=ifelse(Severidad==0,'Unburned','Burned')) %>%
  # mutate(manag=paste(S,manag)) %>%
  group_by(Var,manag,ssp,decade,VEG,S,fire) %>%
  summarise(value = sum(value,na.rm=T),
            Nba= sum(N,na.rm=T),
            num = length(unique(ID_PAR)),
            Nba_p = Nba/num*100) %>% #View()%>% #View()
  ungroup() %>%
  complete(Var,manag,ssp,decade,VEG,S,fire) %>%
  filter(!fire %in% c('Moratalla','Yeste')) %>%
  filter(decade>2020,decade<2101,value>0) 

# table(is.na(ba.n))
  
# ba.n
# ggsave('../Simulaciones_articulo/management_BA.png')

mm <- carbon %>%
  bind_rows(adapt,bau,fire) %>%
  left_join(plotdata) %>%
  filter(value != 'Inf') %>%
  filter(Var=='Shrub_cover_cut') %>%
  filter(VEG %in% c('PN','PH')) %>%
  filter(VEG == 'PN' & fire =='Montmajor')

shrub.n <- carbon %>%
  bind_rows(adapt,bau,fire) %>%
  left_join(plotdata) %>%
  filter(value != 'Inf') %>%
  filter(Var=='Shrub_cover_cut') %>%
  filter(VEG %in% c('PN','PH')) %>%
  filter(VEG == 'PH' & fire !='Montmajor') %>%
  filter(!ID_PAR %in% recovered) %>%
  bind_rows(mm) %>%
  mutate(N = ifelse(value>0,1,0)) %>%
  mutate(decade = year - year %% 10) %>%
  mutate(S=ifelse(Severidad==0,'Unburned','Burned')) %>%
  # mutate(manag=paste(S,manag)) %>%
  group_by(Var,manag,ssp,decade,VEG,S,fire) %>%
  summarise(value = sum(value,na.rm=T),
            Nsh = sum(N),
            num = length(unique(ID_PAR)),
            Nsh_p = Nsh/num*100) %>% #View()
  # complete(Var,manag,ssp,decade,VEG,S,fire,
  #     fill = list(Nsh = 0)) %>% 
  filter(!fire %in% c('Moratalla','Yeste')) %>%
  filter(decade>2020,decade<2101,value>0) #%>%

ba.n %>%
    full_join(shrub.n,by=c('manag','ssp','fire','decade')) %>%
    # filter(S.x=='Unburned') %>%
    filter(fire %in% c('Requena','Montmajor')) %>%
    mutate(Nsh_p=ifelse(is.na(Nsh_p),0,Nsh_p),
           Nba_p=ifelse(is.na(Nba_p),0,Nba_p)) %>%
    filter(decade<2100) %>% #View()
    mutate(ssp = case_when(
          ssp == 'ssp126' ~ 'SSP1-2.6',
          ssp == 'ssp245' ~ 'SSP2-4.5', 
          ssp == 'ssp370' ~ 'SSP3-7.0', 
          ssp == 'ssp585' ~ 'SSP5-8.5', 
    )) %>%
    ggplot(aes(x=decade,y=manag,fill=Nsh_p,size=Nba_p)) +
      geom_point(
      pch=21,
      color='gray20') +
      # geom_smooth(aes(x=year,y=value,color=manag),method = 'loess',se = F) +
      # geom_path(aes(x=year,y=value,color=manag,fill=manag,group=manag)) +
      # geom_point() +
      # scale_color_manual(name='', values = manag_col) +
      # scale_fill_manual(name='', values = manag_col) +
      # geom_hline(yintercept=4.5,color='gray30',lty=2) +
      scale_fill_binned(name='',
          type = 'viridis',
          breaks=seq(0,40,10)
          ) +
      scale_size_continuous(name='',range=c(3,7.5),breaks=c(0,5,10,15)) +
      scale_x_continuous(limits=c(2025,2095)) +
      # ggstats::geom_stripped_rows(color=NA) +
      # ggforestplot::geom_stripes() +
      facet_grid(S.x~ssp) +
      labs(x='',y='') +
      ggthemes::theme_few() +
      theme(legend.position = 'bottom',
            axis.text.x = element_text(angle=0,hjust = 0.5),
            panel.grid.major = element_blank()) +
      theme(strip.background =element_rect(fill="steelblue4",color='black'))+
      theme(strip.text = element_text(colour = 'white',face='bold'))

ggsave('management_porc_unburned_R&M.png',width = 8.3,height = 5,dpi=300)

# cut.n <- carbon %>%
#   bind_rows(adapt,bau,fire) %>%
#   right_join(plotdata) %>%
#   filter(value != 'Inf') %>%
#   filter(Var=='BA_cut') %>%
#   filter(VEG %in% c('PN','PH')) %>%
#   filter(VEG == 'PH' & fire !='Montmajor') %>%
#   filter(!ID_PAR %in% recovered) %>%
#   bind_rows(mm) %>%
#   mutate(N = ifelse(value>0,1,0)) %>%
#   mutate(decade = year - year %% 10) %>%
#   mutate(S=ifelse(Severidad==0,'Unburned','Burned')) %>%
#   # mutate(manag=paste(S,manag)) %>%
#   group_by(Var,manag,ssp,decade,VEG,S,fire) %>%
#   summarise(value = sum(value,na.rm=T),
#             Nba= sum(N,na.rm=T),
#             num = length(unique(ID_PAR)),
#             Nba_p = Nba/num*100) %>% #View()%>% #View()
#   ungroup() %>%
#   complete(Var,manag,ssp,decade,VEG,S,fire) %>%
#   filter(!fire %in% c('Moratalla','Yeste')) %>%
#   filter(decade>2020,decade<2101,value>0) 
