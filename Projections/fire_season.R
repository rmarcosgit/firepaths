library(tidyverse)
library(lubridate)
library(plantecophys)

FM <- function(rh,temp){
  # round(6.8+27.43*exp(-1.05*RHtoVPD(rh,temp)),2) #FM
  round(0.8+20.43*exp(-0.34*RHtoVPD(rh,temp)),2)
}

dfmc <- FM(meteo.year[(s-1),]$RH,meteo.year[(s-1),]$Temp)
lfmc <- (771.8 * fwi.year[(s-1),]$DC)^-0.343

fwi <- read.table('E:/FIREPATHS/meteo/medfate/acces/fwi_acces.txt',header = T,sep = ' ',dec = '.')


fwi.plot <- fwi %>%
  mutate(Year = year(as.Date(DATE))) %>%
  group_by(Year,SCENARIO,ID_INC) %>%
  summarise(DC=quantile(DC,.95)) %>%
  mutate(LFMC=(771.8 * DC)^-0.343) %>%
  ggplot() +
    geom_smooth(aes(x=Year,y=LFMC,color=SCENARIO),method = 'loess',se = F) +
    # geom_line(aes(x=year,y=value,color=manag)) +
    # scale_color_manual(name='', values = manag_col) +
    facet_wrap(~ID_INC) +
    # facet_wrap(~ssp) +
    labs(y='', x='') +
    ggthemes::theme_clean() +
    theme(legend.position = 'bottom',
          axis.text.x = element_text(angle=45,hjust = 1))
fwi.plot    
  

fwi %>%
  mutate(Year = year(as.Date(DATE))) %>%
  mutate(Season = ifelse(FWI>21.3,1,0)) %>%
  group_by(Year,SCENARIO,ID_INC) %>%
  summarise(Season=sum(Season)) %>% 
  ggplot() +
  # geom_smooth(aes(x=Year,y=LFMC,color=SCENARIO),method = 'loess',se = F) +
  geom_smooth(aes(x=Year,y=Season,color=SCENARIO)) +
  # scale_color_manual(name='', values = manag_col) +
  facet_wrap(~ID_INC) +
  # facet_wrap(~ssp) +
  labs(y='', x='') +
  ggthemes::theme_clean() +
  theme(legend.position = 'bottom',
        axis.text.x = element_text(angle=45,hjust = 1))


getDecade <- function(year) {
  year <- ifelse(year<2000, year-1900, year)
  decade <- floor(year/10) * 10
  return (decade)
}

fwi %>% 
  mutate(Year = year(as.Date(DATE))) %>%
  filter(Year>=2020,!ID_INC %in% c('Montmajor','Yeste')) %>%
  mutate(decade = round(Year / 10) * 10)%>%
  mutate(Season = ifelse(FWI>21.3,1,0)) %>%
  group_by(decade,SCENARIO,ID_INC) %>%
  summarise(Season=sum(Season)) %>% 
  ggplot(aes(x=as.factor(decade),y=SCENARIO,fill=Season)) +
    geom_tile(color='white') +
    # scale_fill_manual(name='',
    #                   values = c('lightblue','steelblue3','tomato3','tomato2')) +
    scale_fill_binned(name='',
                      type = 'viridis',breaks=seq(200,2000,300)) +
    # scale_x_continuous(breaks = years) +
    facet_wrap(~ID_INC) +
    labs(y='',x='') +
    coord_equal() +
    ggthemes::theme_pander() +
    # ggtitle('Duración de la temporada de incendios') +
    theme(legend.position = 'bottom',
          axis.text.x = element_text(angle = 90,vjust = .5),
          legend.key.width  = unit(1.5, 'cm'))

ggsave('fire_season.png',width = 6,height = 4,dpi = 150)


