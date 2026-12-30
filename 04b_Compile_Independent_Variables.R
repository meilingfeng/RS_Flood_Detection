library(tidyverse)

Dir<-"D:/Dissertation/02_ch_flood_risk_detection/"

# Script goals:
# Identify and extract date-times where satellite imagery and logger data overlap
# Summarize this data availability for later use in the flood detection assessment


## 1. Load data  --------------------
# Read in balanced datasets
# Add to a list to process faster:
dat<-map(unlist(map(paste0(Dir,"Derived Data/06_Balanced_source_datasets/"),~list.files(.,pattern = "15.csv$",full.names=T))),read.csv)
names(dat)<-c("hls","pal","sent","station")

# Then read auxiliary data for modeling:
# a) monthly NDVI per logger
ndvi<-read.csv(paste0(Dir,"Derived Data/02_satellite_flood_indicators/monthly_NDVI_atloggers_2016_2024.csv"))

# b) high tide dates (new and full moons)
tide<-read.csv(paste0(Dir,"Data/Environmental_Covariates/full_new_moon_dates_2011_2025.csv"))%>%
  mutate(date=mdy(date))%>%
  #create time intervals between spring tides
  arrange(date)%>%
  mutate(lead=lead(date))%>%
  filter(!is.na(lead))%>%
  ungroup()%>%
  dplyr::select(date,lead)

# create a list of dates between each moon date 
tide.dates<-list()
for(i in 1:nrow(tide)){
  temp<-seq(tide[i,]$date, tide[i,]$lead, by="days")
  # pair each date with each spring tide date
  tide.dates[[i]]<-data.frame(moon.date=rep(tide[i,]$date,length(temp)),date=temp)
}
tide.dat<-do.call("rbind",tide.dates)


tide.dat<-tide.dat%>%
  # subtract the spring tide date from all "between" dates to get days since the last spring tide for each date
  mutate(time_since_moon=date-moon.date)%>%
  distinct(date,.keep_all = T)%>%
  mutate(time_since_moon=ifelse(date%in%tide$date,0,time_since_moon))%>%
  dplyr::select(-moon.date)%>%
  mutate(time_since_moon=as.numeric(time_since_moon))


## 2. Select variables for modeling -----------------------
# List of independent variables per source
hls_vars<-c('FLATS_plus','NDWIxu','NDWImcf','TCWet','WIfisher','RED','BLUE','GREEN',"NIR","SWIR1","SWIR2")
pal_vars<-c('HH','HV','HH_HV')
sent_vars<-c('VV_smoothed50','VH_smoothed50','VV_VH_smoothed50')  # common practice is 50m or 5 cell smooth.
station_vars<-c('surf_depth_noaa_15') 
# list the aux variables that could affect flooding
aux_vars<-c('elevation_mllw_15','doy','year','time_since_moon','lat')# Day of year? year (SLR)? elevation? **specify elevation version here
# list the sensor specific confounding factors we need to account for
sent_confound_vars<-c('angle','NDVI')# view angle affects the amount of backscatter, NDVI or veg structure also affects backscatter and optical radiation
pal_confound_vars<-c('NDVI')
opt_confound_vars<-c('redgreen_ratio','NDVI')#ratio of red/green bands (captures variation in water quality)


# Add missing independent variables
dat2<-lapply(dat,function(x){
  # the optical data have a real-time NDVI variable, remove and will replace with the monthly mean per logger
  if("NDVI"%in%names(x)){
    temp<-x %>%
      dplyr::select(-NDVI)
  }else{
    temp<-x
  }

  temp<-temp%>%
    mutate(
      # 1) day of year and year
      datetime=ifelse(nchar(datetime)<=10,paste0(datetime, "00:00:00"),datetime),
      datetime=ymd_hms(datetime),
      date = date(datetime),
      doy = yday(datetime),
      year = year(datetime),
      # 2) flood depth cut off at 0 cm
      surf_depth_cap_5=ifelse(surf_depth_5<0,0,surf_depth_5),
      surf_depth_cap_15=ifelse(surf_depth_15<0,0,surf_depth_15))
      
      # 3) monthly mean NDVI per logger
    temp<-temp%>%
      left_join(ndvi,by=c("logger","year","month"))%>%
      mutate(NDVI=round(NDVI,1))
      # 4) days since new/full moon
    temp<-temp%>%
      left_join(tide.dat,by="date")
    
      # remove rows from satellite datasets missing NDVI since we need it for prediction
      # dont do this for station dataset since we'll only use it for plotting purposes after modeling
    if(x$source[1]!="Station"){
    temp<-temp%>%dplyr::filter(!is.na(NDVI))
    return(temp)
  }else{
    return(temp)
}
})



# select all independent and dependent variables for modeling
hls_dat_brt<-dat2[["hls"]]%>%dplyr::select("logger","datetime","surf_depth_cap_15","flooded_15",
                                           all_of(hls_vars),all_of(opt_confound_vars),all_of(aux_vars))

sent_dat_brt<-dat2[["sent"]]%>%dplyr::select("logger","datetime","surf_depth_cap_15","flooded_15",
                                                 all_of(sent_vars),all_of(sent_confound_vars),all_of(aux_vars))

pal_dat_brt<-dat2[["pal"]]%>%dplyr::select("logger","datetime","surf_depth_cap_15","flooded_15",
                                      all_of(pal_vars),all_of(pal_confound_vars),all_of(aux_vars))

station_dat_brt<-dat2[["station"]]%>%dplyr::select("logger","datetime","surf_depth_cap_15","flooded_15",
                                                       all_of(station_vars),"NDVI",all_of(aux_vars))





## 3. Divide into testing and training data  -------------  
set.seed(123)
k<-10 # number of partitions to make (10 comes to 10% withheld for validation)
# select from each flood class to maintain prevalence of the classes in each group
hls_dat_brt <- hls_dat_brt%>%
  group_by(flooded_15) %>%   
  mutate(group = sample(rep(1:k, length.out = n()))) %>% #rep assigns each row to a group, sample shuffles the group numbers
  ungroup()
sent_dat_brt <- sent_dat_brt%>%
  group_by(flooded_15) %>%   
  mutate(group = sample(rep(1:k, length.out = n()))) %>% 
  ungroup()
pal_dat_brt <- pal_dat_brt%>%
  group_by(flooded_15) %>%   
  mutate(group = sample(rep(1:k, length.out = n()))) %>% 
  ungroup()
station_dat_brt <- station_dat_brt%>%
  group_by(flooded_15) %>%   
  mutate(group = sample(rep(1:k, length.out = n()))) %>% 
  ungroup()


## 4. Write to file -----------------------------
write.csv(hls_dat_brt,paste0(Dir,"Derived Data/07_Flood_detection_model_datasets/hls_flood_detection_dataset_15.csv"),row.names=F)
write.csv(sent_dat_brt,paste0(Dir,"Derived Data/07_Flood_detection_model_datasets/sent_flood_detection_dataset_15.csv"),row.names=F)
write.csv(pal_dat_brt,paste0(Dir,"Derived Data/07_Flood_detection_model_datasets/pal_flood_detection_dataset_15.csv"),row.names=F)
write.csv(station_dat_brt,paste0(Dir,"Derived Data/07_Flood_detection_model_datasets/station_flood_detection_dataset_15.csv"),row.names=F)



