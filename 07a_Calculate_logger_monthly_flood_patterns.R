library(tidyverse)
library(patchwork)

Dir<-"D:/Dissertation/02_ch_flood_risk_detection/"

## read in files 
# flood depth time series from loggers (extended by NOAA stations in some cases)
final_water_dat<-readRDS(paste0(Dir,"Derived Data/04_logger_evaluation_datasets/logger_flood_timeseries.rds"))



## 1. Group logger time series into monthly periods ----------------------

monthly_floods<-final_water_dat%>%
# remove ground water loggers and extended observations from NOAA
  filter(type!="ground" & noaa==0)%>%
# identify distinct, continuous monitoring periods for each logger
  arrange(site,logger,datetime)%>%
  group_by(site,logger)%>%
    # first get the amount of time between sequential time steps
  mutate(int_length=as.numeric(difftime(datetime, lag(datetime), units = "mins")),
         int_length=replace_na(int_length,0),
    # separate into different monitoring periods if over 12 hour gap between observations 
    # Enough time to miss one of the daily tide cycles
         monitoring_period = cumsum(int_length>720),
      # cumsum makes a running count of periods since it tallies the 1's each time the int_length threshold is exceeded
         logger_period=paste(logger,monitoring_period,sep="_"))%>%
  ungroup()


# remove monitoring periods with less than 28 days
valid_months<-monthly_floods%>%
  group_by(site,logger,monitoring_period,logger_period)%>%
  summarize(period_length=round(as.numeric(difftime(last(datetime),first(datetime),units="days"))))%>%
  filter(period_length>=28)%>%
  ungroup()


# divide periods with at least a month of monitoring into 28 day intervals
monthly_floods2<-monthly_floods%>%
  filter(logger_period%in%valid_months$logger_period)%>%
  group_by(logger,monitoring_period)%>%
  arrange(logger,monitoring_period,datetime)%>%
  mutate(days_since_start=as.numeric(difftime(datetime, first(datetime), units = "days")),
         interval_28d = floor(days_since_start / 28)
  )%>%
  ungroup()%>%
  group_by(logger,monitoring_period,interval_28d)%>%
  mutate(int_length=round(as.numeric(difftime(last(datetime), first(datetime), units = "days"))))%>%
  # remove monthly intervals less than 28 days
  filter(int_length==28)%>%
  # label each interval as the month-year that it most encompasses
  mutate(month_year=paste(names(which.max(table(as.character(month)))),names(which.max(table(as.character(year)))),sep="_"))%>%
  ungroup()



## 2. Calculate flood patterns for each monthly period ----------------------
monthly_flood_dat<-monthly_floods2%>%
  group_by(site,logger,monitoring_period,month_year,elevation_mllw_5,lat,long,state)%>%
  #get time intervals for each period
  mutate(time_interval=first(datetime) %--% last(datetime),
  #get the proportion of each period where water levels were at or above the ground surface and the max water level
         flood_freq=round(mean(surf_depth_5>=0),2)*100,
         max_depth=max(surf_depth_5)*100,
         max_depth=ifelse(max_depth<0,0,max_depth),
         max_depth_95=quantile(surf_depth_5,probs=0.98)*100,
         max_depth_95=ifelse(max_depth_95<0,0,max_depth_95))%>%
  ungroup()%>%
  group_by(site,logger,monitoring_period,month_year,tide_label,elevation_mllw_5,lat,long,state, time_interval,
           flood_freq,max_depth,max_depth_95)%>%
  #repeat flood pattern calculations by tide phase
  summarise(flood_freq_tide=round(mean(surf_depth_5>=0),2)*100,
            max_depth_tide=max(surf_depth_5)*100,
            max_depth_tide=ifelse(max_depth_tide<0,0,max_depth_tide),
            max_depth_95_tide=quantile(surf_depth_5,probs=0.98)*100,
            max_depth_95_tide=ifelse(max_depth_95_tide<0,0,max_depth_95_tide))%>%
  ungroup()

# monthly flooding frequencies at 3 tide phases calculated from logger data 
write.csv(monthly_flood_dat,paste0(Dir,"Derived Data/04_logger_evaluation_datasets/logger_monthly_flood_freq_5.csv"),row.names=F)





## 3. Look at change in flood patterns over time --------------
# want to know how much these patterns change to determine if it's feasible to extend satellite image acquisition periods to adjacent months/years
# https://msk678.github.io/Farbenblind.html 

# Filter for loggers with more than 1 monthly period
test<-monthly_flood_dat%>%
  mutate(date=dmy(paste0("1-",gsub("_", "-", month_year))))%>%
  arrange(logger,date)%>%
  group_by(logger)%>%
  mutate(num_periods=length(unique(month_year)))%>%
  filter(num_periods>1)%>%
  ungroup()%>%
  distinct(site,logger,date,.keep_all = T)

# Plot these monthly periods over time for each logger
p1<-ggplot(test%>%filter(state%in%c("ME","NH","RI","CT")),aes(x=date,y=flood_freq,group=logger,color=site))+
  geom_line()+
  scale_color_manual(values=c("#332288",  "#44AA99", "#999933",
                              "#DDCC77","#CC6677", "#882255"))+
  theme_classic(base_size=12)+
  labs(title="New England (Maine, Rhode Island, Connecticut)")
p2<-ggplot(test%>%filter(state%in%c("NY")),aes(x=date,y=flood_freq,group=logger,color=site))+
  geom_line()+
  scale_color_manual(values=c("#000000","#004949","#009292","#FF6DB6","#FFB6DB",
                              "#490092","#006DDB","#B66DFF","#6DB6FF","#B6DBFF",
                              "#920000","#924900","#DB6D00","#24FF24","#FFFF6D") )+
  theme_classic(base_size=12)+
  labs(title="New York")
p3<-ggplot(test%>%filter(state%in%c("NJ","DE")),aes(x=date,y=flood_freq,group=logger,color=site))+
  geom_line()+
  scale_color_manual(values=c("#332288", "#88CCEE", "#44AA99", "#117733","#999933",
                              "#DDCC77","#CC6677", "#882255"))+
  theme_classic(base_size=12)+
  labs(title="New Jersey and Delaware")

p1/p2/p3

p1<-ggplot(test%>%filter(state%in%c("ME","NH","RI","CT")),aes(x=date,y=max_depth,group=logger,color=site))+
  geom_line()+
  scale_color_manual(values=c("#332288",  "#44AA99", "#999933",
                              "#DDCC77","#CC6677", "#882255"))+
  theme_classic(base_size=12)+
  labs(title="New England (Maine, Rhode Island, Connecticut)")
p2<-ggplot(test%>%filter(state%in%c("NY")),aes(x=date,y=max_depth,group=logger,color=site))+
  geom_line()+
  scale_color_manual(values=c("#000000","#004949","#009292","#FF6DB6","#FFB6DB",
                              "#490092","#006DDB","#B66DFF","#6DB6FF","#B6DBFF",
                              "#920000","#924900","#DB6D00","#24FF24","#FFFF6D") )+
  theme_classic(base_size=12)+
  labs(title="New York")
p3<-ggplot(test%>%filter(state%in%c("NJ","DE")),aes(x=date,y=max_depth,group=logger,color=site))+
  geom_line()+
  scale_color_manual(values=c("#332288", "#88CCEE", "#44AA99", "#117733","#999933",
                              "#DDCC77","#CC6677", "#882255"))+
  theme_classic(base_size=12)+
  labs(title="New Jersey and Delaware")

(p1/p2/p3)+plot_layout(guides="collect",axis_titles = "collect")
# seem to change quite a bit. Maybe not best to buffer by months





