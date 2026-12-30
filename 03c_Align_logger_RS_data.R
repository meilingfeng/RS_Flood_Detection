library(tidyverse)
library(data.table)

Dir<-"D:/Dissertation/02_ch_flood_risk_detection/"

# Script goals:
# Identify and extract date-times where satellite imagery and logger data overlap

## 1. read in files 
# flood depth time series from loggers (extended by NOAA stations in some cases)
final_water_dat<-readRDS(paste0(Dir,"Derived Data/04_logger_evaluation_datasets/logger_flood_timeseries.rds"))
  #mutate(datetime=ifelse(nchar(datetime)<=10,paste0(datetime, "00:00:00"),datetime),
  #       datetime=ymd_hms(datetime))

# Cband SAR flood indicators for every Sentinel-1 pixel at loggers between 2016-2025
sent_ind<-read.csv(paste0(Dir,"Derived Data/02_satellite_flood_indicators/sentinel1_flood_indicators_2016_2024.csv"))%>%
  mutate(datetime=ymd_hms(datetime))

# Lband SAR flood indicators for every PALSAR pixel at loggers between 2016-2025
pal_ind<-read.csv(paste0(Dir,"Derived Data/02_satellite_flood_indicators/PASLAR_flood_indicators_2016_2024.csv"))%>%
  mutate(datetime=ymd_hms(datetime))

# Optical flood indicators for every clear HLS pixel at loggers between 2016-2025
hls_ind<-read.csv(paste0(Dir,"Derived Data/02_satellite_flood_indicators/HLS_flood_indicators_2016_2024.csv"))%>%
  mutate(datetime_rs=ymd_hms(datetime_rs))




## 1. Align satellite and logger observations by date-time --------------------
# Join each satellite observation to logger data based on their nearest time points
  # use the data.table package
sat_dat<-list(hls_ind,pal_ind,sent_ind)
logger_sat_join<-list() # empty list to hold joined data for each satellite source
for(i in 1:length(sat_dat)){
logger_dt <- final_water_dat%>%
  mutate(datetime_log=datetime)%>%
  dplyr::select(-site)%>%
  as.data.table()
if("datetime_rs"%in%names(sat_dat[[i]])){
sat_dt <- sat_dat[[i]]%>%
  mutate(datetime=datetime_rs)%>%
  as.data.table()}else{
sat_dt <- sat_dat[[i]]%>%
  mutate(datetime_rs=datetime)%>%
  as.data.table()
  }
  # setting keys tells data.table to group rows by logger, and within those groups sort by datetime
  # it also sets logger and datetime as the lookup key for joining
setkey(logger_dt, logger, datetime)
setkey(sat_dt, logger, datetime)

logger_sat_join[[i]] <- as.data.frame(sat_dt[logger_dt, roll = "nearest"])%>%
  mutate(diff=as.numeric(abs(datetime_rs-datetime_log),units="mins"))%>%
  # remove datetime joins that are more than 15 minutes apart 
  filter(diff<=15)%>%
  group_by(logger,datetime_rs)%>%
  # when multiple logger observation are within 15 minutes of an image, select the closest one
  filter(diff==min(diff))%>%
  ungroup()
}

names(logger_sat_join)<-c("hls","pal","sent")


logger_sat_join<-map2(logger_sat_join,c("HLS","PALSAR-2","Sentinel-1"),function(x,y){
  # fix naming conventions. Want the time stamp to reflect the logger observation 
    x %>%
      dplyr::select(-datetime) %>%
      rename(datetime=datetime_log)%>%
    #remove ground loggers since we want to evaluate accuracy across flood depths. 
    # flood depths from ground loggers are not reliable and just keeping the ground water levels would misinform the true prevalence of dry periods
    filter(type!="ground")
})


## 2. Filter for consistent SAR sensor parameters --------------------
# PALSAR has only ascending orbit, orbit numbers 37-42
logger_sat_join[["pal"]]%>%
  group_by(orbitDir,orbitNum)%>%
  count()
  # angle is consistent- far(49), near(26)
min(logger_sat_join[["pal"]]$angle_far);max(logger_sat_join[["pal"]]$angle_far)
min(logger_sat_join[["pal"]]$angle_near);max(logger_sat_join[["pal"]]$angle_near)
  # may need to account for orbit number, but not angle

# Sentinel-1 has primarily ascending orbit (1674 images vs 242), 
  # orbits 33, 62, 106, 135
  # in both orbit directions, angles range from ~31-45
print(logger_sat_join[["sent"]]%>%
  mutate(angle=round(angle))%>%
  group_by(orbitDir,orbitNum,platform,angle)%>%
  count(),
  n=40)
print(logger_sat_join[["sent"]]%>%
        group_by(orbitDir,orbitNum)%>%
        count(),
      n=40)
logger_sat_join[["sent"]]%>%
        group_by(orbitDir)%>%
        count()
  # Angle varies
min(logger_sat_join[["sent"]]$angle);max(logger_sat_join[["sent"]]$angle)
  # may need to account for orbit number and view angle in model

  # filter to include just the ascending orbit (reduces image count to 1674)
logger_sat_join[["sent"]]<-logger_sat_join[["sent"]]%>%
  filter(orbitDir=="ASCENDING")




## 3. Write aligned satellite indicator/logger depths to file --------------------
# HLS indicators joined to logger measurements based on timestamps within 15 minutes of each other
write.csv(logger_sat_join[["hls"]],paste0(Dir,"Derived Data/05_Aligned_logger_satellite_data/hls_logger_join.csv"), row.names=F)
# sentinel 1 indicators joined to logger measurements based on timestamps within 15 minutes of each other
write.csv(logger_sat_join[["sent"]],paste0(Dir,"Derived Data/05_Aligned_logger_satellite_data/sent_logger_join.csv"), row.names=F)
# PALSAR indicators joined to logger measurements based on timestamps within 15 minutes of each other
write.csv(logger_sat_join[["pal"]],paste0(Dir,"Derived Data/05_Aligned_logger_satellite_data/pal_logger_join.csv"), row.names=F)


