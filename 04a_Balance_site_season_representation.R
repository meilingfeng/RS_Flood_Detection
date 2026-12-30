library(tidyverse)
library(data.table)
library(patchwork)
Dir<-"D:/Dissertation/02_ch_flood_risk_detection/"

# Script goals:
# Identify and extract date-times where satellite imagery and logger data overlap
# Summarize this data availability for later use in the flood detection assessment


## 1. read in files -------------------------
# First data sets for each data source:
  # Hold data source tables in a list
logger_join<-list()
  # a ) HLS indicators joined to logger measurements based on timestamps within 15 minutes of each other
logger_join[[1]]<-read.csv(paste0(Dir,"Derived Data/05_Aligned_logger_satellite_data/hls_logger_join.csv"))%>%
  mutate(datetime=ifelse(nchar(datetime)<=10,paste0(datetime, "00:00:00"),datetime),
         datetime=ymd_hms(datetime))

  # b) sentinel 1 indicators joined to logger measurements based on timestamps within 15 minutes of each other
logger_join[[2]]<-read.csv(paste0(Dir,"Derived Data/05_Aligned_logger_satellite_data/sent_logger_join.csv"))%>%
  mutate(datetime=ifelse(nchar(datetime)<=10,paste0(datetime, "00:00:00"),datetime),
         datetime=ymd_hms(datetime))

  # c) PALSAR indicators joined to logger measurements based on timestamps within 15 minutes of each other
logger_join[[3]]<-read.csv(paste0(Dir,"Derived Data/05_Aligned_logger_satellite_data/pal_logger_join.csv"))%>%
  mutate(datetime=ifelse(nchar(datetime)<=10,paste0(datetime, "00:00:00"),datetime),
         datetime=ymd_hms(datetime))

  # d) flood depth time series at loggers based on NOAA tide station water levels and logger elevations
logger_join[[4]]<-read.csv(paste0(Dir,"Derived Data/03_station_flood_estimates/station_flood_timeseries.csv"))%>%
  mutate(datetime=ifelse(nchar(datetime)<=10,paste0(datetime, "00:00:00"),datetime),
         datetime=ymd_hms(datetime))

  # name the list of data sources
names(logger_join)<-c("hls","sent","pal","station")






## 2. Balance samples across marsh sites/seasons ---------------------------
# Want to sample close to the same number of observations from sites per season 
# Will allow us to estimate the year-round prevalence of flood depths/vegetation types in marshes across this region
# Want to optimize the models to predict across that prevalence

  #### 2 a) Group observations by site/season -----
logger_join<-map2(logger_join,c("HLS","Sentinel-1","PALSAR-2","Station"),function(x,y){
  
  x%>%
    # remove ground loggers since we want to evaluate accuracy across flood depths. 
    # flood depths from ground loggers are not reliable and just keeping the ground water levels would change the true prevalence of dry periods
    filter(type!="ground")%>%
    mutate(source=y,
           #give each row a unique ID to aid in row thinning later on
           id=paste0(source,row_number()),
           # assign each row to a site/season 
           month=month(datetime),
           season=case_when(
             month%in%c(3:5)~"spring",
             month%in%c(6:8)~"summer",
             month%in%c(9:11)~"fall",
             month%in%c(12,1:2)~"winter"),
           group=paste(site,season,sep="_"))
  
})


  #### 2 b) Balance sample sizes -----
# We are starting with datasets that have extended observations from extrapolating from noaa tide stations
# this noaa data will help us balance by first ADDING observations to groups with few observations
# Now we can start randomly removing observations from groups with a lot of observations

# To avoid throwing out too much data, we will half the range of group sizes found in each source
# We'll do so by removing observations from sites/seasons above the 50th percentile of N, to this percentile.

# Calculate the 50th percentile of N per group, per data source
counts.orig<-lapply(logger_join,function(x){
  if("noaa"%in%names(x)){
  x%>%
    filter(noaa==0)%>%
    group_by(site,season)%>%
    count()%>%
    ungroup()%>%
    summarise(n=ceiling(quantile(n,probs=0.5)))
  }else{
    x%>%
      group_by(site,season)%>%
      count()%>%
      ungroup()%>%
      summarise(n=ceiling(quantile(n,probs=0.5)))
  }
  
})
counts<-lapply(logger_join,function(x){
  as.numeric(x%>%
               group_by(site,season)%>%
               count()%>%
               ungroup()%>%
               summarise(n=ceiling(quantile(n,probs=0.5)))%>%
    # if the 50th percentile is less than 20, make it 20 to retain overall training data size
    # if the 50th percentile is more than 1000, make it 1000 to reduce model training time
               mutate(n=case_when(
                 n>1000~1000,
                 .default = n))
  )
})

# Calculate the amount of observations to remove from each group, per data source
dat_to_thin<-map2(logger_join, counts, function(x,y){
  x%>%
    group_by(site,season)%>%
    mutate(n=n(),#starting N per group
           cap=y,#target N per group
           n_remove=ifelse((n-cap)>0,n-cap,0),#N to remove
    )%>%
    #select just the groups over the cap
    filter(n>cap)%>%
    ungroup()
})



# Start by thinning for satellite data
# First, randomly remove noaa data until 50th percentile is reached or no noaa data remains
  # start with dry observations 
  # (doing 100% of the cut off results in too many flooded obs lost, 40% flood prev for opt and cband, 75% for station)
  # (try doing 90% of the cut off for sat data except pal, 70% for station data)
remove_noaa_dry<-lapply(dat_to_thin[1:3],function(x){
  set.seed(123)
  if(nrow(x)>300){#identifies the palsar data
  x%>%
    filter(noaa==1&flooded_15==0)%>% ### switch to 5m here
    group_by(site,season)%>%
    group_modify(~ slice_sample(
      .x,
      n = ceiling((.x$n_remove[1])*0.8)
    )) %>%
    # then calculate remaining observations to drop
    mutate(n_remove2=n_remove-n())%>%
    ungroup()
  }else{
    x%>%
      filter(noaa==1&flooded_15==0)%>%
      group_by(site,season)%>%
      group_modify(~ slice_sample(
        .x,
        n = .x$n_remove[1]
      )) %>%
      # then calculate remaining observations to drop
      mutate(n_remove2=n_remove-n())%>%
      ungroup()
  }
})


# Then remove logger data until the 50th percentile is reached 
  # start with dry observations
remove_logger_sat_dry<-map2(dat_to_thin[1:3],remove_noaa_dry,function(x,y){
  set.seed(123)
  if(nrow(x)>300){#identifies the palsar data
  x%>%
    filter(noaa==0&flooded_15==0)%>%
    left_join(y%>%dplyr::select(site,season,n_remove2)%>%distinct(),by=c("site","season"))%>%
    mutate(n_remove2=ifelse(is.na(n_remove2),n_remove,n_remove2))%>%
    filter(n_remove2!=0)%>%
    group_by(site,season)%>%
    group_modify(~ slice_sample(
      .x,
      n = ceiling((.x$n_remove2[1])*0.80)
    )) %>%
    # then calculate remaining observations to drop
    mutate(n_remove3=n_remove2-n())%>%
    ungroup()
  }else{
    x%>%
      filter(noaa==0&flooded_15==0)%>%
      left_join(y%>%dplyr::select(site,season,n_remove2)%>%distinct(),by=c("site","season"))%>%
      mutate(n_remove2=ifelse(is.na(n_remove2),n_remove,n_remove2))%>%
      filter(n_remove2!=0)%>%
      group_by(site,season)%>%
      group_modify(~ slice_sample(
        .x,
        n = .x$n_remove2[1]
      )) %>%
      # then calculate remaining observations to drop
      mutate(n_remove3=n_remove2-n())%>%
      ungroup()
  }
})


# Repeat filtering for flooded observations with remaining N, again starting with NOAA and then logger data
remove_noaa_wet<-map2(dat_to_thin[1:3],remove_noaa_dry,function(x,y){
  x%>%
    filter(noaa==1&flooded_15==1)%>%
    #add updated N to remove after filtering NOAA dry obs
    left_join(y%>%dplyr::select(site,season,n_remove2)%>%distinct(),by=c("site","season"))
})

remove_noaa_wet<-map2(remove_noaa_wet,remove_logger_sat_dry,function(x,y){
  set.seed(123)
  temp<-x%>%
    #add updated N to remove after filtering logger dry obs
    left_join(y%>%dplyr::select(site,season,n_remove3)%>%distinct(),by=c("site","season"))%>%
    mutate(n_remove4=case_when(
      is.na(n_remove2)&is.na(n_remove3)~n_remove,
      (is.na(n_remove3))&!(is.na(n_remove2))~n_remove2,
      (is.na(n_remove2))&!(is.na(n_remove3))~n_remove3,
      !(is.na(n_remove2))&!(is.na(n_remove3))~n_remove3))%>%
    filter(n_remove4!=0)
  if(nrow(temp)>0){
    temp<-temp%>%
    group_by(site,season)%>%
    group_modify(~ slice_sample(
      .x,
      n = .x$n_remove4[1]
    )) %>%
    # then calculate remaining observations to drop
    mutate(n_remove4=n_remove4-n())%>%
    ungroup()
    return(temp)
  }else{
    return(temp)
  }
})

remove_logger_sat_wet<-map2(dat_to_thin[1:3],remove_noaa_dry,function(x,y){
  x%>%
    filter(noaa==0&flooded_15==1)%>%
    #add updated N to remove after filtering NOAA dry obs
    left_join(y%>%dplyr::select(site,season,n_remove2)%>%distinct(),by=c("site","season"))
})
remove_logger_sat_wet<-map2(remove_logger_sat_wet,remove_logger_sat_dry,function(x,y){
  x%>%
    #add updated N to remove after filtering NOAA dry obs
    left_join(y%>%dplyr::select(site,season,n_remove3)%>%distinct(),by=c("site","season"))
})

remove_logger_sat_wet<-map2(remove_logger_sat_wet,remove_noaa_wet,function(x,y){
  set.seed(123)
  temp<-x%>%
    #add updated N to remove after filtering logger dry obs
    left_join(y%>%dplyr::select(site,season,n_remove4)%>%distinct(),by=c("site","season"))%>%
    mutate(n_remove5=case_when(
      is.na(n_remove2)&is.na(n_remove3)&is.na(n_remove4)~n_remove,
      (is.na(n_remove4))&(is.na(n_remove3))&!(is.na(n_remove2))~n_remove2,
      (is.na(n_remove4))&!(is.na(n_remove3))~n_remove3,
      !(is.na(n_remove4))~n_remove4))%>%
    filter(n_remove5!=0)
  if(nrow(temp)>0){
    temp<-temp%>%
      group_by(site,season)%>%
      group_modify(~ slice_sample(
        .x,
        n = .x$n_remove5[1]
      )) %>%
      # then calculate remaining observations to drop
      mutate(n_remove5=n_remove5-n())%>%
      ungroup()
    return(temp)
  }else{
    return(temp)
  }
})


# Now filter the station data, prioritizing dry observations first
set.seed(123)
remove_logger_station_dry<-dat_to_thin[[4]]%>%
  group_by(site,season)%>%
  filter(flooded_15==0)%>%
  group_modify(~ slice_sample(
    .x,
    n = ceiling((.x$n_remove[1])*0.8)
  )) %>%
  # then calculate remaining observations to drop
  mutate(n_remove2=n_remove-n())%>%
  ungroup()

set.seed(123)
remove_logger_station_wet<-dat_to_thin[[4]]%>%
  filter(flooded_15==1)%>%
  #add updated N to remove after filtering NOAA dry obs
  left_join(remove_logger_station_dry%>%dplyr::select(site,season,n_remove2)%>%distinct(),by=c("site","season"))%>%
  mutate(n_remove2=ifelse(is.na(n_remove2),n_remove,n_remove2))%>%
  filter(n_remove2!=0)%>%
  group_by(site,season)%>%
  group_modify(~ slice_sample(
    .x,
    n = .x$n_remove2[1]
  )) %>%
  ungroup()

# Combine the rows of noaa and logger data to remove for the satellite data sets
remove_all_dry<-map2(remove_noaa_dry,remove_logger_sat_dry,function(x,y){
  dat1<-dplyr::select(x,id)
  dat2<-dplyr::select(y,id)
  return(rbind(dat1,dat2))
})
remove_all_wet<-map2(remove_noaa_wet,remove_logger_sat_wet,function(x,y){
  dat1<-dplyr::select(x,id)
  dat2<-dplyr::select(y,id)
  return(rbind(dat1,dat2))
})
remove_all<-map2(remove_all_wet,remove_all_dry,function(x,y){
  dat1<-dplyr::select(x,id)
  dat2<-dplyr::select(y,id)
  return(rbind(dat1,dat2))
})

# Add the rows to remove from the station data set
remove_all[[4]]<-rbind(remove_logger_station_dry%>%dplyr::select(id),remove_logger_station_wet%>%dplyr::select(id))

# Remove the randomly selected rows from the data sets
logger_join2<-map2(logger_join,remove_all,function(x,y){
  x%>%
    filter(!(id%in%y$id))%>%
    dplyr::select(-id)
})





## 3. Summarize data availability ------------------------------------

#### 3a) Was adding NOAA data helpful? -----
# number of satellite observations without noaa extensions
lapply(logger_join2[1:3],function(x){
 x%>%group_by(noaa)%>%count()
})
# proportion of noaa extension data
lapply(logger_join2[1:3],function(x){
  nrow(x%>%filter(noaa==1))/nrow(x)
})
# half noaa data. Just about doubles availability for all satellite sources


#### 3b) Get count of flooded vs dry images -----
#before and after balancing
lapply(logger_join,function(x){x%>%group_by(flooded_15)%>%count()})
lapply(logger_join,function(x){mean(x$flooded_15)})
# true prevalence from all the logger data is 0.23 for flooded

lapply(logger_join2,function(x){x%>%group_by(flooded_15)%>%count()})
lapply(logger_join2,function(x){mean(x$flooded_15)})
#  Pal still low 0.12
# balancing sites/seasons also balances flood classes .27 for hls, .3 for pal, .3 for stations

# without adding noaa data
lapply(logger_join2[1:3],function(x){x%>%filter(noaa==0)%>%group_by(flooded_15)%>%count()})
lapply(logger_join2[1:3],function(x){mean(x[x$noaa==0,]$flooded_15)})
# adding noaa data decreases this balance across flood classes slightly


#### 3c) Plot freq of observations across sites/seasons -----
# HLS
p1<-logger_join2[["hls"]] %>%
  mutate(flooded=ifelse(flooded_15==1,"Flooded","Dry"))%>%
         count(site, season, flooded)%>%
         tidyr::complete(site,season,flooded,fill=list(n=0))%>%
  mutate(
    y_lab = paste(flooded, season, sep = "\n")
  )%>%
  ggplot(aes(site,
           y_lab,
           fill = n)) +
  geom_tile() +
  scale_fill_viridis_c() +
  labs(y = "Flood class x Season",
       fill = "Observations") +
  theme_bw()
p2<-logger_join[["hls"]] %>%
  mutate(flooded=ifelse(flooded_15==1,"Flooded","Dry"))%>%
  count(site, season, flooded)%>%
  tidyr::complete(site,season,flooded,fill=list(n=0))%>%
  mutate(
    y_lab = paste(flooded, season, sep = "\n")
  )%>%
  ggplot(aes(site,
             y_lab,
             fill = as.numeric(n))) +
  geom_tile() +
  scale_fill_viridis_c() +
  labs(y = "Flood class x Season",
       fill = "Observations") +
  theme_bw()


#Palsar
p3<-logger_join2[["pal"]] %>%
  mutate(flooded=ifelse(flooded_15==1,"Flooded","Dry"))%>%
  count(site, season, flooded)%>%
  tidyr::complete(site,season,flooded,fill=list(n=0))%>%
  mutate(
    y_lab = paste(flooded, season, sep = "\n")
  )%>%
  ggplot(aes(site,
             y_lab,
             fill = as.numeric(n))) +
  geom_tile() +
  scale_fill_viridis_c(breaks=c(0,2,4,6,8,10)) +
  labs(y = "Flood class x Season",
       fill = "Observations") +
  theme_bw()
p4<-logger_join[["pal"]] %>%
  mutate(flooded=ifelse(flooded_15==1,"Flooded","Dry"))%>%
  count(site, season, flooded)%>%
  tidyr::complete(site,season,flooded,fill=list(n=0))%>%
  mutate(
    y_lab = paste(flooded, season, sep = "\n")
  )%>%
  ggplot(aes(site,
             y_lab,
             fill = as.numeric(n))) +
  geom_tile() +
  scale_fill_viridis_c() +
  labs(y = "Flood class x Season",
       fill = "Observations") +
  theme_bw()


p5<-logger_join2[["sent"]] %>%
  mutate(flooded=ifelse(flooded_15==1,"Flooded","Dry"))%>%
  count(site, season, flooded)%>%
  tidyr::complete(site,season,flooded,fill=list(n=0))%>%
  mutate(
    y_lab = paste(flooded, season, sep = "\n")
  )%>%
  ggplot(aes(site,
             y_lab,
             fill = n)) +
  geom_tile() +
  scale_fill_viridis_c() +
  labs(y = "Flood class x Season",
       fill = "Observations") +
  theme_bw()
p6<-logger_join[["sent"]] %>%
  mutate(flooded=ifelse(flooded_15==1,"Flooded","Dry"))%>%
  count(site, season, flooded)%>%
  tidyr::complete(site,season,flooded,fill=list(n=0))%>%
  mutate(
    y_lab = paste(flooded, season, sep = "\n")
  )%>%
  ggplot(aes(site,
             y_lab,
             fill = n)) +
  geom_tile() +
  scale_fill_viridis_c() +
  labs(y = "Flood class x Season",
       fill = "Observations") +
  theme_bw()


#before and after balancing
p1/p2#hls

p3/p4#pal

p5/p6#sent




#### 3d) Number of observations, loggers, and sites per source -----
# combine the balanced data sets across sources
sum_list<-list()
sum_list[[1]]<-logger_join2[["hls"]]%>%
  dplyr::select(datetime,month,season,logger,site,flooded_5,flooded_15,surf_depth_5,surf_depth_15,state,source)
sum_list[[2]]<-logger_join2[["sent"]]%>%
  dplyr::select(datetime,month,season,logger,site,flooded_5,flooded_15,surf_depth_5,surf_depth_15,state,source)
sum_list[[3]]<-logger_join2[["pal"]]%>%
  dplyr::select(datetime,month,season,logger,site,flooded_5,flooded_15,surf_depth_5,surf_depth_15,state,source)
sum_list[[4]]<-logger_join2[["station"]]%>%
  dplyr::select(datetime,month,season,logger,site,flooded_5,flooded_15,surf_depth_5,surf_depth_15,state,source)

dat_all<-do.call('rbind',sum_list)



sum_list2<-list()
sum_list2[[1]]<-logger_join[["hls"]]%>%
  dplyr::select(datetime,month,season,logger,site,flooded_5,flooded_15,surf_depth_5,surf_depth_15,state,source)
sum_list2[[2]]<-logger_join[["sent"]]%>%
  dplyr::select(datetime,month,season,logger,site,flooded_5,flooded_15,surf_depth_5,surf_depth_15,state,source)
sum_list2[[3]]<-logger_join[["pal"]]%>%
  dplyr::select(datetime,month,season,logger,site,flooded_5,flooded_15,surf_depth_5,surf_depth_15,state,source)
sum_list2[[4]]<-logger_join[["station"]]%>%
  dplyr::select(datetime,month,season,logger,site,flooded_5,flooded_15,surf_depth_5,surf_depth_15,state,source)

dat_all2<-do.call('rbind',sum_list2)

# tally number of images, sites, states covered by each source
dat_availability_bal<-dat_all%>%
  group_by(source)%>%
  summarise(n_images=n(),
            prev_flooded_5=round(mean(flooded_5),2),
            prev_flooded_15=round(mean(flooded_15),2),
            n_loggers=length(unique(logger)),
            n_sites=length(unique(site)),
            n_states=length(unique(state)),
            states=toString(sort(unique(state))),
            months=toString(sort(unique(month)))
  )

#write to file
write.csv(dat_availability_bal,paste0(Dir,"Derived Data/Tables/balanced_dat_availability.csv"),row.names=F)



dat_availability<-dat_all2%>%
  group_by(source)%>%
  summarise(n_images=n(),
            prev_flooded_5=round(mean(flooded_5),2),
            prev_flooded_15=round(mean(flooded_15),2),
            n_loggers=length(unique(logger)),
            n_sites=length(unique(site)),
            n_states=length(unique(state)),
            states=toString(sort(unique(state))),
            months=toString(sort(unique(month)))
  )

#write to file
write.csv(dat_availability,paste0(Dir,"Derived Data/Tables/unbalanced_dat_availability.csv"),row.names=F)




# tally monthly coverage by images
ggplot(dat_all, 
       aes(x=as.factor(month)))+
  geom_bar(aes(fill=source),position = "dodge")




## 4. Write balanced datasets to file --------------------
# HLS 
write.csv(logger_join2[["hls"]],paste0(Dir,"Derived Data/06_Balanced_source_datasets/hls_balanced_logger_join_15.csv"), row.names=F)
# sentinel 1 
write.csv(logger_join2[["sent"]],paste0(Dir,"Derived Data/06_Balanced_source_datasets/sent_balanced_logger_join_15.csv"), row.names=F)
# PALSAR
write.csv(logger_join2[["pal"]],paste0(Dir,"Derived Data/06_Balanced_source_datasets/pal_balanced_logger_join_15.csv"), row.names=F)
# stations
write.csv(logger_join2[["station"]],paste0(Dir,"Derived Data/06_Balanced_source_datasets/station_balanced_logger_join_15.csv"), row.names=F)


