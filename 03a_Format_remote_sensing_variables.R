

##Script goals:
# Load and format remote sensing data for flood indicator analyses

library(tidyverse)

#Set data directory to the location of the Water_Loggers folder
Dir<-"D:/Dissertation/02_ch_flood_risk_detection/"


## 1. Load RS data

# Harmonized Landsat and Sentinel 2 optical data (reso = 30m)
hls<-read.csv(paste0(Dir,"Data/Environmental_Covariates/HLS_timeseries/HLS_timeseries_all_loggers_5mbuff.csv"))%>%
  dplyr::select(contains("mean"),Date,Time,logger,site)%>%
  mutate(satellite_date=ymd(gsub("_","-",Date)),
         datetime = ymd_hms(paste(Date, Time), tz = "UTC"))%>%
  rename_with(~ sub("_mean$", "", .x))%>%
  dplyr::select(-Date,-Time)%>%
  mutate(logger=case_when(
    logger=="Tidepool"~"Tidepool.Creek",
    logger=="Southern Pool"~"Southern.Pool",
    logger=="Witches Creek"~"Witches.Creek",
    logger=="Ditches"~"Ditches.Creek",
    logger=="Southern Drainage"~"Southern.Drainage",
    logger=="High Marsh"~"High.Marsh",
    logger=="21216812_Seavey_Well3"~"21216812-Seavey_Well3",
    TRUE~logger
  ))# offset was already applied to HLS??
#there are some duplicates on specific dates, but the band values are pretty much the same, remove these duplicates
hls2<-hls%>%
  distinct(datetime,satellite_date,site,logger,.keep_all = T)



# Sentinel 1 c band radar data (reso = 10m)
  # load data that was smoothed with a 50-m median window to remove speckle noise
sent_smooth<-map(list.files(path=paste0(Dir,"Data/Environmental_Covariates/SAR_timeseries/Sentinel1/Noise_reduction/window_50"), pattern = ".csv$",full.names = T),
                read.csv)
sent_smooth2<-map(sent_smooth,function(x){
  if("VV_mean"%in%names(x)&"VH_mean"%in%names(x)){
    dat<-mutate(x,polar="VVVH")
  }else{
    dat<-mutate(x,polar="VV",VH_mean=NA)
  }
  dat<-dat%>%
    dplyr::select(contains("mean"),Date,Time,logger,site,orbitDir,orbitNum,platform,polar)%>%
    mutate(satellite_date=ymd(gsub("_","-",Date)),
           datetime = ymd_hms(paste(Date, Time), tz = "UTC"))%>%
    rename_with(~ sub("_mean$", "", .x))%>%
    dplyr::select(-Date,-Time)%>%
    mutate(logger=case_when(
      logger=="Tidepool"~"Tidepool.Creek",
      logger=="Southern Pool"~"Southern.Pool",
      logger=="Witches Creek"~"Witches.Creek",
      logger=="Ditches"~"Ditches.Creek",
      logger=="Southern Drainage"~"Southern.Drainage",
      logger=="High Marsh"~"High.Marsh",
      logger=="21216812_Seavey_Well3"~"21216812-Seavey_Well3",
      TRUE~logger
    ))
  return(dat)
})
sent_smooth2<-do.call('rbind',sent_smooth2)
sent_smooth2<-sent_smooth2%>%
  filter(polar=="VVVH")
sent_smooth2<-rename(sent_smooth2,VV_smoothed50=VV,VH_smoothed50=VH)
  #remove duplicate observations
sent_ind<-sent_smooth2%>%
  distinct(datetime,satellite_date,site,logger,platform,orbitNum,orbitDir,angle,.keep_all=T)





# Palsar 2 L-band radar data (no descending data, only acsending available) (reso = 25m)
pal_list<-map(list.files(path=paste0(Dir,"Data/Environmental_Covariates/SAR_timeseries/PALSAR2"), pattern = "5mbuff.csv$",full.names = T),
           read.csv)
pal_list2<-map(pal_list,function(x){
  if("HH_mean"%in%names(x)){
    dat<-mutate(x,polar="HHHV")
  }else{
    dat<-mutate(x,polar="HH",HV_mean=NA)%>%
      rename(HH_mean=mean)
  }
  dat<-dat%>%
    dplyr::select(contains("mean"),Date,Time,logger,site,orbitDir,orbitNum,polar,angle_far,angle_near)%>%
    mutate(satellite_date=ymd(gsub("_","-",Date)),
           datetime = ymd_hms(paste(Date, Time), tz = "UTC"))%>%
    rename_with(~ sub("_mean$", "", .x))%>%
    dplyr::select(-Date,-Time)%>%
    mutate(logger=case_when(
      logger=="Tidepool"~"Tidepool.Creek",
      logger=="Southern Pool"~"Southern.Pool",
      logger=="Witches Creek"~"Witches.Creek",
      logger=="Ditches"~"Ditches.Creek",
      logger=="Southern Drainage"~"Southern.Drainage",
      logger=="High Marsh"~"High.Marsh",
      logger=="21216812_Seavey_Well3"~"21216812-Seavey_Well3",
      TRUE~logger
    ))
  return(dat)
})
pal<-do.call('rbind',pal_list2)
plot(pal_list2[[1]]$HH,pal_list2[[2]]$HH)
pal2<-pal%>%
  filter(polar=="HHHV")
  #remove duplicate observations
pal_ind<-pal2%>%
  distinct(datetime,satellite_date,site,logger,orbitNum,orbitDir,.keep_all=T)






# 2. Transform spectral bands into flooding indicators ---------------------
  # HLS
hls_ind<-hls2%>%
  mutate(evi= 2.5*(NIR - RED)/(NIR + 6 * RED - 7.5 * BLUE + 1), #Huete, 1998
         NDWIflats=(RED-SWIR1)/(RED+SWIR1),
         FLATS_plus=1-(1/(1+exp(1.51+12.5+NDWIflats-41.2*evi))), # FLATS+ is from Julien et al who expanded FLATS beyond Landsat to other sensors and fixed a typo in the og FLATs
         NDWIxu=(GREEN-SWIR1)/(GREEN+SWIR1),
         NDWImcf=(GREEN-NIR)/(GREEN+NIR),
         NDVI= (NIR-RED)/(NIR+RED),
         TCWet=(0.1511*BLUE)+(0.1973*GREEN)+(0.3283*RED)+(0.3407*NIR)-(0.7117*SWIR1)-(0.4559*SWIR2),
         WIfisher=1.7204+(171*GREEN)+(3*RED)-(70*NIR)-(45*SWIR1)-(71*SWIR2),
         # also add a variable to account for changes in water color
         redgreen_ratio=RED/GREEN)%>%
  dplyr::select(-c("NDWIflats"))



  # Sentinel 1 
sent_ind2<-sent_ind%>%
  #VV and VH respond differently to flooding in veg, in these situations, their ratio does a better job at detecting flooding
  mutate(VV_VH_smoothed50=VV_smoothed50/VH_smoothed50)

# PALSAR 
pal_ind2<-pal_ind%>%
  #need to convert to decibles
  mutate(
  #VV and VH respond differently to flooding in veg, in these situations, their ratio does a better job at detecting flooding
         HH_HV=HH/HV)




## 3. remove any outliers ---------------------------
hls_ind <- hls_ind%>%
  # remove any outliers (Difference indicies above 1 and below -1) N=243 out of 103488
  filter(!(NDVI > 1 | NDVI < -1) | is.na(NDVI))%>%
  filter(!(NDWImcf > 1 | NDWImcf < -1) | is.na(NDWImcf))%>%
  filter(!(NDWIxu > 1 | NDWIxu < -1) | is.na(NDWIxu))%>%
  rename(datetime_rs=datetime)



hist(pal_ind2$HV)
hist(sent_ind2$VH_smoothed50)
sent_ind2<-sent_ind2%>%
  filter(!(VV_smoothed50 < -40) | is.na(VV_smoothed50))


## 4. Also caluclate monthly NDVI at each logger to account for phenological changes in veg -------------------------
ndvi<-hls_ind%>%
  mutate(month=month(satellite_date),
         year=year(satellite_date))%>%
  group_by(logger,month,year)%>%
  summarise(NDVI=max(NDVI,na.rm=T))

## 5. Write final datasets to file -------------------------
# Cband SAR flood indicators for every Sentinel-1 pixel at loggers between 2016-2025
write.csv(sent_ind2,paste0(Dir,"Derived Data/01_satellite_flood_indicators/sentinel1_flood_indicators_2016_2024.csv"),row.names=F)
# Lband SAR flood indicators for every PALSAR pixel at loggers between 2016-2025
write.csv(pal_ind2,paste0(Dir,"Derived Data/01_satellite_flood_indicators/PASLAR_flood_indicators_2016_2024.csv"),row.names=F)
# Optical flood indicators for every clear HLS pixel at loggers between 2016-2025
write.csv(hls_ind,paste0(Dir,"Derived Data/01_satellite_flood_indicators/HLS_flood_indicators_2016_2024.csv"),row.names=F)
#max NDVI per month at each logger
write.csv(ndvi,paste0(Dir,"Derived Data/satellite_flood_indicators/monthly_NDVI_atloggers_2016_2024.csv"),row.names=F)

