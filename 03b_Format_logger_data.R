library(httr2) #to query NOAA data
library(mapview)
library(tidyverse)
library(data.table)
library(bbmle)
library(performance)
library(slider)
library(sf)

Dir<-"D:/Dissertation/02_ch_flood_risk_detection/"

# 1. Load and format ground truthed flood measures -----------------------------

# Load water logger TS data
logger_dat<-readRDS(paste0(Dir,"Derived Data/01_Cleaned_water_logger_data/all_water_logger_depth_data.rds"))%>%
  mutate(depth=depth2)%>%
  dplyr::select(-depth2)

# remove any outliers (just appear to be Lido in 24-25)
hist(logger_dat$depth)
logger_dat2<-logger_dat%>%
  filter(!abs(depth)>6)

# remove any depths that appear odd when the loggers were installed or extracted
# 20183477_Seavey_Well4a (index 1), 21216812-Seavey_Well3 (5), 21216813_CascadeBrk_SC1 (6) need to drop the first day of data
test<-logger_dat2%>%
  filter(logger%in%unique(logger_dat2$logger)[c(1,5,6)],
  )

ggplot(test,aes(x=datetime,y=depth))+
  geom_line(aes(color=logger))+
  coord_cartesian(
    xlim = c(
      ymd_hms("2023-09-25 00:00:00"),
      ymd_hms("2023-10-01 00:00:00")
    ))
logger_dat2<-logger_dat2%>%
  filter(!(logger%in%c("20183477_Seavey_Well4a", "21216812-Seavey_Well3", "21216813_CascadeBrk_SC1")&datetime<ymd_hms("2023-09-26 00:00:00")))


# fix any site/logger naming discrepancies with logger location data
logger_dat2<-logger_dat2%>%
  mutate(site=case_when(
    site=="Buck"~"Buckaloo",
    site=="Cattus"~"Cattus Island",
    site=="Cedar"~"Cedar Creek",
    site=="Supawna"~"Supawna Meadows",
    site=="Misp"~"Mispillion",
    site=="Dennis"~"Dennis Creek",
    site=="Murder"~"Murderkill",
    site%in%c("PH1","PH2")~"Prime Hook",
    site=="SMM"~"Salt Meadow Marsh",
    site=="PM"~"Port Mahon",
    TRUE~site
  ),
  logger=ifelse(logger=="Sp_Sp_14","SP_SP_14",logger))

# read in elevation surrounding each logger to identify when the marsh surface is likely to be inundated (all within range of elevations taken at franco's loggers, measures at loggers are closer to max, relative differences between loggers appear to be similar
logger_elv<-read.csv(paste0(Dir,"Derived Data/01_Cleaned_water_logger_data/all_logger_locations_OWremoved_attribs.csv"))%>%
  #fix any logger naming discrepancies with water TS data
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

# read in the filtered logger locations with open water locations removed
log_locs<-st_read(paste0(Dir,"Derived Data/01_Cleaned_water_logger_data/all_logger_locations_openwater_removed.shp"))%>%
  #fix any logger naming discrepancies with water TS data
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


# Check naming alignment between water and logger location data
sort(unique(logger_dat2$site))
sort(unique(logger_elv$site))
unique(logger_elv[!logger_elv$site%in%logger_dat2$site,]$site)#sites missing in depth data - furbish and GMM did not have NAVD88 data
unique(logger_dat2[!logger_dat2$site%in%logger_elv$site,]$site)#sites missing in location data - we removed thorne, accab, and scarb river since it only had tide gauges not loggers in saltmarsh


sort(unique(logger_dat2$logger))
t<-sort(unique(logger_elv$logger))
unique(logger_elv[!logger_elv$logger%in%logger_dat2$logger,]$logger)#loggers missing in depth data - furbish and GMM did not have NAVD88 data, DI 24, ELD 21, MP and MS 2024 did not have NAVD88 data, ne trib of the SMM data did not have associated water depth data, removed cedar pool because of odd data
unique(logger_dat2[!logger_dat2$logger%in%logger_elv$logger,]$logger)#loggers missing in location data - we removed scarb river since it only had tide gauges not loggers in saltmarsh, additional loggers are in open water



# add elevation to logger data
logger_dat3<-logger_dat2%>%
  inner_join(logger_elv, by =c("site","logger"))%>%#only keep logger data that has a location record
  # add a variable that measures the depth of water relative to the marsh surface
  mutate(surf_depth_15=round(depth-elevation_navd88_15,2),
         surf_depth_5=round(depth-elevation_navd88_5,2))%>%
  filter(logger%in%log_locs$logger)#remove loggers placed at crossings or open water



#label if the logger is surface or ground water. Only use ground water to test if there is any flooding or no flooding (cut off depths a few time steps before and after 0, see what the rate of increase is)
logger_dat3<-read.csv(paste0(Dir,"Data/Water_Loggers/logger_type.csv"))%>%
  right_join(logger_dat3,by="logger")%>%
  mutate(type=ifelse(is.na(type),"marsh",type))



# 2. Extrapolate water levels from NOAA Co-ops --------------------------
#### 2a) get station locations that are closest to loggers --------------------------
# https://api.tidesandcurrents.noaa.gov/api/prod/

# Get a list of water level stations 
  #https://tidesandcurrents.noaa.gov/map/
  # culter farris wharf ME 8411060
  # bar harbor ME 8413320
  # portland ME 8418150
  # seavey island ME 8419870
  # boston MA 8443970
  # Woodshole MA 8447930
  # new bedford harbor MA 8447636
  # fall river MA 8447386
  # new port RI 8452660
  # conimicut light RI 8452944
  # providence RI 8454000
  # new london CT 8461490
  # bridgeport CT 8467150
  # new haven CT 8465705
  # kings point NY 8516945
  # montauk NY 8510560
  # the battery NY 8518750
  # sandy hook NJ 8531680
  # atlantic city NJ 8534720
  # cape may NJ 8536110
  # ship john shoal NJ 8537121
  # brandywine shoal light NJ 8555889
  # lewes DE 8557380
  # reedy point DE 8551910
  # delaware city DE 8551762


# Download all station location metadata
resp <- request("https://api.tidesandcurrents.noaa.gov/mdapi/prod/webapi/stations.json") %>%
  req_perform()

stations <- resp %>%
  resp_body_json() %>%
  pluck("stations")

stations<-do.call('rbind',stations)

# Extract coordinates
stations <- stations%>%
  as.data.frame()%>%
  transmute(
    id,
    name,
    lat,
    lon = lng,
    state
  )%>%
  filter(id%in%c("8418150","8443970","8447930","8447386","8452660","8454000","8461490", # new haven 8465705, among others, does not have navd88
                 "8467150","8510560","8518750","8534720","8536110","8557380","8551910"))%>%#get rid of kings point since it is close to ocean side LI points, sandy hook too since it is close to ATT sites, remove seavey island since it is missing data
  unnest(cols=everything())

stations_loc<-st_as_sf(stations,coords = c("lon","lat"),crs=4326)%>%
  st_transform(st_crs(log_locs))


mapview::mapview(log_locs,col.regions="blue")+
  mapview::mapview(stations_loc,col.regions="red")

# get the nearest tide station for each logger, while also taking into account whether the logger is in a bay or open ocean.
log_locs$station<-unlist(map(st_nearest_feature(log_locs, stations_loc),function(x){return(stations_loc[x,]$id)}))

log_locs_station_pair<-left_join(st_drop_geometry(log_locs),dplyr::select(stations_loc,id,name),by=c("station"="id"))

mapview::mapview(log_locs,col.regions="blue")+
  mapview::mapview(stations_loc[stations_loc$id%in%log_locs_station_pair$station,],col.regions="red")

# save these location files for later mapping
st_write(log_locs,paste0(Dir,"Derived Data/01_Cleaned_water_logger_data/all_log_locs_ow_removed_withstations.shp"),append=F)
st_write(stations_loc,paste0(Dir,"Derived Data/03_station_flood_estimates/NE_station_locations.shp"),append=F)
write.csv(log_locs_station_pair%>%dplyr::select(logger,station), paste0(Dir,"Derived Data/01_Cleaned_water_logger_data/log_station_pairs.csv"), row.names = F)


#### 2b) Align NOAA and water logger observations --------------------------
  # run this if NOAA water data need to be downloaded. Otherwise read in the files.
if(!file.exists(paste0(Dir,"Data/NOAA_Tides/WL_16_25_",unique(log_locs_station_pair$station)[1],".csv"))){
#create a sequence of monthly start end dates for study period
months<-seq(ymd("2016-01-01"), ymd("2025-12-01"), by = "1 month")
month_ranges <- data.frame(
  begin = months,
  end   = months %>% add_with_rollback(months(1))+(days(-1))
)
month_ranges$row<-seq_len(nrow(month_ranges))


get_water_data<-function(station,begin,end){
resp <- request("https://api.tidesandcurrents.noaa.gov/api/prod/datagetter") %>%
  req_url_query(
    product = "water_level",
    application = "my_app",
    begin_date = format(begin,"%Y%m%d"),
    end_date   = format(end,"%Y%m%d"),
    station    = station,
    datum      = "NAVD",
    units      = "metric",
    time_zone  = "gmt",
    format     = "json"
  ) %>%
  req_perform()

json <- resp %>%
  resp_body_json() 

if(is.null(json$data)){
  return(data.frame())
}

data.frame(
  station=station,
  time=json$data %>% map_chr("t"),
  water_level = json$data %>% map_chr("v") %>% as.numeric()
)
}

#NOAA co-ops api
# t= time stamp
#v = water level
#s = water level SD (uncertainty)
#f = flags (quality)
#q= quality code (0= good, 1= suspect, etc...)

# loop over all stations and months

grid <- expand.grid(list(
  station = log_locs_station_pair$station,
  row=seq_len(nrow(month_ranges))
))%>%
  distinct()%>%
  left_join(month_ranges,by="row")%>%
  dplyr::select(-row)%>%
  arrange(station)

station_list<-list()
for(i in 1:length(unique(grid$station))){
dat <- grid[grid$station==unique(grid$station)[i],]
dat <-pmap_dfr(
  dat,
  ~ get_water_data(..1, ..2, ..3)
)

station_list[[i]]<-dat
write.csv(dat,paste0(Dir,"Data/NOAA_Tides/WL_16_25_",unique(grid$station)[i],".csv"),row.names=F)
}
}else{
  station_list<-list()
  for(i in 1:length(unique(log_locs_station_pair$station))){
  station_list[[i]]<- read.csv(paste0(Dir,"Data/NOAA_Tides/WL_16_25_",unique(log_locs_station_pair$station)[i],".csv"))
  }
}




  # combine noaa station data into 1 table
station_dat<-do.call('rbind',station_list)%>%
  mutate(datetime=ymd_hm(time),
         station_datetime=datetime,
         station=as.factor(station),
         station_station=station)%>%
  dplyr::select(-time)

  # screen the noaa data
   #how many missing water level observations?
station_dat%>%
  group_by(station)%>%
  summarise(sum(is.na(water_level)))

  # add some station supplementary data that will be needed for later analyses
    # 1 .categorize water levels into high, med, and low tide
      # break the distribution of water levels at each station into 3rds
station_dat<-station_dat%>%
  group_by(station) %>%
  mutate(
    tide = ntile(water_level, 3),
    tide_label = c("Low", "Mid", "High")[tide]
  ) %>%
  dplyr::select(-tide)%>%
  ungroup()

ggplot(station_dat[station_dat$station==unique(station_dat$station)[1],],aes(x=datetime,y=water_level))+
  geom_line(aes(color=tide_label))
    # 2. Get the offset between NAVD88 and MLLW at each station to convert logger elevations relative to MLLW
logger_elv_offset<-read.csv(paste0(Dir,"Data/NOAA_Tides/logger_stations_NAVD88_MLLW_offsets.csv"))%>%
  mutate(station=as.factor(station))
station_dat<-station_dat%>%
  left_join(logger_elv_offset,by="station")


  
  # join the nearest station id to the logger data
logger_dat4<-logger_dat3%>%
  left_join(dplyr::select(log_locs_station_pair,logger,station),by="logger")%>%
  mutate(station=as.factor(station),
         datetime_logger=datetime,
         station_logger=station)

  # Join the noaa data to logger data based on nearest time point to logger data
logger_dt6 <- as.data.table(logger_dat4)
station_dt <- as.data.table(station_dat)

setkey(logger_dt6, station, datetime)
setkey(station_dt, station, datetime)

logger_nooa_join <- as.data.frame(station_dt[logger_dt6, roll = "nearest"])%>%
  mutate(diff=as.numeric(abs(station_datetime-datetime_logger),units="mins"))%>%
  # remove datetime joins that are more than 3 minutes apart (removes 2026 data from Nicolette- only extracted NOAA data through 2025)
  filter(diff<=3)

  # remove matched noaa data missing water levels (none)
logger_noaa_join2<-logger_nooa_join%>%
  filter(!is.na(water_level))


#### 2c) Evaluate relationships between logger depths and NOAA depths --------------------------
  # coarsest temporal res across the logger data is 30 min
  # best we can do across all the data is test if a 30 min- 1hr lag in the NOAA improves alignment
unique(logger_noaa_join2$step)

logger_noaa_join3<-logger_noaa_join2%>%
  #create lags and leads up to 5 hours
  group_by(logger,monitoring_period)%>%
  arrange(logger,monitoring_period,datetime)%>%
  #30 min
  mutate(water_level_lag_30=case_when(
    step==5 ~ lag(water_level,6),
    step==6 ~ lag(water_level,5),
    step==10 ~ lag(water_level,3),
    step==15 ~ lag(water_level,2),
    step==30 ~ lag(water_level,1)
  ),
  #1 hour
  water_level_lag_60=case_when(
    step==5 ~ lag(water_level,12),
    step==6 ~ lag(water_level,10),
    step==10 ~ lag(water_level,6),
    step==15 ~ lag(water_level,4),
    step==30 ~ lag(water_level,2)
  ),
  #1.5 hours
  water_level_lag_90=case_when(
    step==5 ~ lag(water_level,18),
    step==6 ~ lag(water_level,15),
    step==10 ~ lag(water_level,9),
    step==15 ~ lag(water_level,6),
    step==30 ~ lag(water_level,3)
  ),
  #2 hours
  water_level_lag_120=case_when(
    step==5 ~ lag(water_level,24),
    step==6 ~ lag(water_level,20),
    step==10 ~ lag(water_level,12),
    step==15 ~ lag(water_level,8),
    step==30 ~ lag(water_level,4)
  ),
  #2.5 hours
  water_level_lag_150=case_when(
    step==5 ~ lag(water_level,30),
    step==6 ~ lag(water_level,25),
    step==10 ~ lag(water_level,15),
    step==15 ~ lag(water_level,10),
    step==30 ~ lag(water_level,5)
  ),
  #3 hours
  water_level_lag_180=case_when(
    step==5 ~ lag(water_level,36),
    step==6 ~ lag(water_level,30),
    step==10 ~ lag(water_level,18),
    step==15 ~ lag(water_level,12),
    step==30 ~ lag(water_level,6)
  ),
  #3.5 hours
  water_level_lag_210=case_when(
    step==5 ~ lag(water_level,42),
    step==6 ~ lag(water_level,35),
    step==10 ~ lag(water_level,21),
    step==15 ~ lag(water_level,14),
    step==30 ~ lag(water_level,7)
  ),
  #4 hours
  water_level_lag_240=case_when(
    step==5 ~ lag(water_level,48),
    step==6 ~ lag(water_level,40),
    step==10 ~ lag(water_level,24),
    step==15 ~ lag(water_level,16),
    step==30 ~ lag(water_level,8)
  ),
  #4.5 hours
  water_level_lag_270=case_when(
    step==5 ~ lag(water_level,54),
    step==6 ~ lag(water_level,45),
    step==10 ~ lag(water_level,27),
    step==15 ~ lag(water_level,18),
    step==30 ~ lag(water_level,9)
  ),
  #5 hours
  water_level_lag_300=case_when(
    step==5 ~ lag(water_level,60),
    step==6 ~ lag(water_level,50),
    step==10 ~ lag(water_level,30),
    step==15 ~ lag(water_level,20),
    step==30 ~ lag(water_level,10)
  ),
  #0.5 hours
  water_level_lead_30=case_when(
    step==5 ~ lead(water_level,6),
    step==6 ~ lead(water_level,5),
    step==10 ~ lead(water_level,3),
    step==15 ~ lead(water_level,2),
    step==30 ~ lead(water_level,1)
  ),
  #1 hour
  water_level_lead_60=case_when(
    step==5 ~ lead(water_level,12),
    step==6 ~ lead(water_level,10),
    step==10 ~ lead(water_level,6),
    step==15 ~ lead(water_level,4),
    step==30 ~ lead(water_level,2)
    ), 
  #1.5 hours
  water_level_lead_90=case_when(
      step==5 ~ lead(water_level,18),
      step==6 ~ lead(water_level,15),
      step==10 ~ lead(water_level,9),
      step==15 ~ lead(water_level,6),
      step==30 ~ lead(water_level,3)
    ),
  #2 hours
  water_level_lead_120=case_when(
      step==5 ~ lead(water_level,24),
      step==6 ~ lead(water_level,20),
      step==10 ~ lead(water_level,12),
      step==15 ~ lead(water_level,8),
      step==30 ~ lead(water_level,4)
    ),
  #2.5 hours
  water_level_lead_150=case_when(
    step==5 ~ lead(water_level,30),
    step==6 ~ lead(water_level,25),
    step==10 ~ lead(water_level,15),
    step==15 ~ lead(water_level,10),
    step==30 ~ lead(water_level,5)
  ),  
  #3 hours
  water_level_lead_180=case_when(
    step==5 ~ lead(water_level,36),
    step==6 ~ lead(water_level,30),
    step==10 ~ lead(water_level,18),
    step==15 ~ lead(water_level,12),
    step==30 ~ lead(water_level,6)),
  #3.5 
  water_level_lead_210=case_when(
    step==5 ~ lead(water_level,42),
    step==6 ~ lead(water_level,35),
    step==10 ~ lead(water_level,21),
    step==15 ~ lead(water_level,14),
    step==30 ~ lead(water_level,7)),
  #4
  water_level_lead_240=case_when(
    step==5 ~ lead(water_level,48),
    step==6 ~ lead(water_level,40),
    step==10 ~ lead(water_level,24),
    step==15 ~ lead(water_level,16),
    step==30 ~ lead(water_level,8)),
  #4.5
  water_level_lead_270=case_when(
    step==5 ~ lead(water_level,54),
    step==6 ~ lead(water_level,45),
    step==10 ~ lead(water_level,27),
    step==15 ~ lead(water_level,18),
    step==30 ~ lead(water_level,9)),
  #5 hours
  water_level_lead_300=case_when(
    step==5 ~ lead(water_level,60),
    step==6 ~ lead(water_level,50),
    step==10 ~ lead(water_level,30),
    step==15 ~ lead(water_level,20),
    step==30 ~ lead(water_level,10)))%>%
  ungroup()%>%
  # remove observations without a lead or lag up to 5 hours (trims 5 hours off of the ends of each observation period)
  dplyr::filter(!(is.na(water_level_lag_300)|is.na(water_level_lead_300)))



data_count<-logger_noaa_join3%>%
  group_by(logger)%>%
  count()
  #each logger has 2500-90,000 data points 


  # use noaa data to predict logger depths
    # use lm since we expect a 1:1 relationship and values are continuous (gaussian distribution)
mod_list<-list() #to hold all the time shift models per logger
mod_tab_list<-list()# to hold the model comparison table for each logger
mod_names<-c("no change", "lag 30","lag 60","lag 90","lag 120","lag 150", "lag 180","lag 210","lag 240","lag 270","lag 300","lead 30","lead 60","lead 90", "lead 120","lead 150","lead 180","lead 210","lead 240","lead 270","lead 300")
loggers<-unique(logger_noaa_join3$logger)

for(i in 1:length(loggers)){
temp<-logger_noaa_join3%>%filter(logger%in%loggers[i])
mod_list[[1]]<-lm(depth~water_level,data=temp)
mod_list[[2]]<-lm(depth~water_level_lag_30,data=temp)
mod_list[[3]]<-lm(depth~water_level_lag_60,data=temp)
mod_list[[4]]<-lm(depth~water_level_lag_90,data=temp)
mod_list[[5]]<-lm(depth~water_level_lag_120,data=temp)
mod_list[[6]]<-lm(depth~water_level_lag_150,data=temp)
mod_list[[7]]<-lm(depth~water_level_lag_180,data=temp)
mod_list[[8]]<-lm(depth~water_level_lag_210,data=temp)
mod_list[[9]]<-lm(depth~water_level_lag_240,data=temp)
mod_list[[10]]<-lm(depth~water_level_lag_270,data=temp)
mod_list[[11]]<-lm(depth~water_level_lag_300,data=temp)
mod_list[[12]]<-lm(depth~water_level_lead_30,data=temp)
mod_list[[13]]<-lm(depth~water_level_lead_60,data=temp)
mod_list[[14]]<-lm(depth~water_level_lead_90,data=temp)
mod_list[[15]]<-lm(depth~water_level_lead_120,data=temp)
mod_list[[16]]<-lm(depth~water_level_lead_150,data=temp)
mod_list[[17]]<-lm(depth~water_level_lead_180,data=temp)
mod_list[[18]]<-lm(depth~water_level_lead_210,data=temp)
mod_list[[19]]<-lm(depth~water_level_lead_240,data=temp)
mod_list[[20]]<-lm(depth~water_level_lead_270,data=temp)
mod_list[[21]]<-lm(depth~water_level_lead_300,data=temp)

  # label the models by their lag or lead time
names(mod_list)<-mod_names

#Diagnostics
#mod<-mod_list[[17]]
#overdispersed?
#chisq <- sum(resid(mod, type='pearson')^2)
#chisq/df.residual(mod) 
#1-pchisq(chisq, df.residual(mod))

#check that each variable is linearly related (plots should have no trend in residuals across predictors) GOOD
#ggplot(data.frame(x1=temp$water_level,pearson=residuals(mod_list[[17]],type="pearson")),
#       aes(x=x1,y=pearson)) +
#  geom_point() +
#  theme_bw()

#ggplot(data.frame(x1=temp$datetime,pred=predict(mod_list[[17]],temp)),
#       aes(x=x1,y=pred)) +
#  geom_line() +
#  theme_bw()

#ggplot(temp, aes(x=water_level_lead_180, y= depth)) +
#  geom_point()+
#  theme_bw()

# Check nromality of residuals
#qqnorm(residuals(mod_list[[2]]))

  

  # evaluate models
    # correlation between logger and noaa depths
corr_tab<-temp%>%
  dplyr::select(depth,contains("water_level"))%>%
  as.matrix%>%
  cor%>%
  as.data.frame()%>%
  rownames_to_column(var="var1")%>%
  gather(var2,value,-var1)%>%
  filter(var2=="depth"&var1!="depth")%>%
  dplyr::select(mod_names=var1,cor=value)%>%
  mutate(mod_names=case_when(
    mod_names=="water_level"~"no change",
    mod_names=="water_level_lag_30"~"lag 30",
    mod_names=="water_level_lag_60"~"lag 60",
    mod_names=="water_level_lead_30"~"lead 30",
    mod_names=="water_level_lead_60"~"lead 60",
    mod_names=="water_level_lead_90"~"lead 90",
    mod_names=="water_level_lead_120"~"lead 120",
    mod_names=="water_level_lead_150"~"lead 150",
    mod_names=="water_level_lead_180"~"lead 180",
    mod_names=="water_level_lead_210"~"lead 210",
    mod_names=="water_level_lead_240"~"lead 240",
    mod_names=="water_level_lead_270"~"lead 270",
    mod_names=="water_level_lead_300"~"lead 300",
    mod_names=="water_level_lag_90"~"lag 90",
    mod_names=="water_level_lag_120"~"lag 120",
    mod_names=="water_level_lag_150"~"lag 150",
    mod_names=="water_level_lag_180"~"lag 180",
    mod_names=="water_level_lag_210"~"lag 210",
    mod_names=="water_level_lag_240"~"lag 240",
    mod_names=="water_level_lag_270"~"lag 270",
    mod_names=="water_level_lag_300"~"lag 300"
  ))

    # root mean squared error of noaa depth preditions
    # normalized RMSE (divide by the range of the response to account for differences in tidal range among sites)
rmse_stand<-do.call(rbind, lapply(mod_list, function(x){sqrt(mean(residuals(x)^2))/(max(temp$depth)-min(temp$depth))}))%>%
  as.data.frame()%>%
  rename(RMSE_stand=V1)

    # R squared and non normalized RMSE of noaa depth predictions
summ.table <- do.call(rbind, lapply(mod_list, model_performance))%>% #For GLMMs
  as.data.frame()%>%
  dplyr::select(starts_with("R"))


    # get the final model comparison table
mod_tab_list[[i]]<-as.data.frame(AICtab(mod_list,  weights=T, base=T,logLik=T,nobs=nrow(temp),sort=F,mnames=mod_names))%>%
  cbind(summ.table)%>%
  cbind(rmse_stand)%>%
  rownames_to_column(var="mod_names")%>%
  left_join(corr_tab,by="mod_names")%>%
  # select row with the model with the highest correlation for each logger (mostly corresponds with low AIC and avoids selecting negative correlations)
  filter(cor==max(cor,na.rm=T))%>%
  head(1)
}

  # combine the best models across loggers
mod_tab<-do.call("rbind",mod_tab_list)%>%
  cbind(loggers)
  # look at the distribution of their performance
hist(mod_tab$R2)
hist(mod_tab$RMSE)
hist(mod_tab$cor)
ggplot(mod_tab,aes(x=mod_names))+
  geom_bar()

  # get best performing models - loggers where we can probably extrapolate at
  # high R2 >0.8 
good_mods<-mod_tab%>%
  filter(R2>=0.8)
i<-26
test<-logger_noaa_join3%>%
  filter(logger==good_mods[i,]$logger)
if(good_mods[i,]$mod_names!="no change"){
test<-test%>%
  pivot_longer(cols=c(paste0("water_level_",gsub(" ","_",good_mods[i,]$mod_names)),"depth"),names_to = "sensor",values_to = "depth")
}else{
test<-test%>%
  pivot_longer(cols=c("water_level","depth"),names_to = "sensor",values_to = "depth")
}
ggplot()+
  geom_line(data=test[c(1:(nrow(test)/6)),],aes(x=datetime, y=depth,linetype = sensor),color="darkorange")
# 2, 15, 19, 20, 21, 22, 26 doesn't look that aligned (dampened tides)


#check the moderate performing models
med_mods<-mod_tab%>%
  filter(R2<0.8&R2>0.3)
i<-27
test<-logger_noaa_join3%>%
  filter(logger==med_mods[i,]$logger)
if(med_mods[i,]$mod_names!="no change"){
  test<-test%>%
    pivot_longer(cols=c(paste0("water_level_",gsub(" ","_",med_mods[i,]$mod_names)),"depth"),names_to = "sensor",values_to = "depth")
}else{
  test<-test%>%
    pivot_longer(cols=c("water_level","depth"),names_to = "sensor",values_to = "depth")
}
ggplot()+
  geom_line(data=test[c(1:(nrow(test)/10)),],aes(x=datetime, y=depth,linetype = sensor),color="darkorange")

# 5, 6, 7, 8, 9, 10, 12, 13, 14, 18, 19, 25, 26 looks pretty aligned



#check the "bad" performing models based on low R2
bad_mods<-mod_tab%>%
  filter(R2<=0.3)

i<-81
test<-logger_noaa_join3%>%
  filter(logger==bad_mods[i,]$logger)
if(bad_mods[i,]$mod_names!="no change"){
  test<-test%>%
    pivot_longer(cols=c(paste0("water_level_",gsub(" ","_",bad_mods[i,]$mod_names)),"depth"),names_to = "sensor",values_to = "depth")
}else{
  test<-test%>%
    pivot_longer(cols=c("water_level","depth"),names_to = "sensor",values_to = "depth")
}
ggplot()+
  geom_line(data=test[c(1:(nrow(test)/4)),],aes(x=datetime, y=depth,linetype = sensor),color="darkorange")

#1,3, 17, 19, 33 looks aligned (low R2 is because ground elevation of logger is well above the mean tide line, so tide changes below this elevation arent picked up by the logger)



#### 2d) Interpolate outside the logger deployment period based on NOAA data -------------------------- 
# For loggers with well aligned water levels...
extrap<-rbind(good_mods[-c(2, 15, 19:22, 26),], med_mods[c(5:10, 12:14, 18, 19, 25, 26),], bad_mods[c(1,3, 17, 19, 33),])
# get stations linked to loggers
station_transformations<-left_join(extrap,log_locs_station_pair%>%dplyr::select(logger,station),by=c("loggers"="logger"))%>%
  distinct(station,mod_names,loggers)

# avoid false lags and leads in the NOAA time series by:
  # 1. remove missing data in the station data 
station_dat2<-station_dat%>%
  filter(!is.na(water_level))%>%
  # 2. mark gaps in the time series as different monitoring periods
  arrange(station,datetime)%>%
  group_by(station)%>%
  mutate(int_length=as.numeric(difftime(datetime, lag(datetime), units = "mins")))%>%
    # remove the first and last obs in the overall time series, don't have a lag or lead
  filter(!is.na(int_length))%>%
    # if intervals exceed more than 6 min, mark as separate monitoring periods
  mutate(monitoring_period = cumsum(int_length>6))%>%#cumsum makes a running count of periods since it tallies the 1's each time the int_length threshold is exceeded
  ungroup()

# create lags and leads based on what is in the top models for the aligned loggers
unique(station_transformations$mod_names)
station_dat3<-station_dat2%>%
  dplyr::filter(station%in%station_transformations$station)%>%
  group_by(station,monitoring_period)%>%
  mutate(lead_180=lead(water_level,30),
         lead_210=lead(water_level,35),
         lead_240=lead(water_level,40),
         lag_30=lag(water_level,5),
         lag_60=lag(water_level,10)
         )%>%
  ungroup()%>%
  # remove observations without a lead of 4 hours (trims 4 hours off of the end of each observation period) or lag of 60 (trims 1 hour off the beginning)
  dplyr::filter(!(is.na(lag_60)|is.na(lead_240)))%>%
  rename(no_change=water_level)%>%
  # pivot the table so each row is a transformation for a specific logger on a specific date
  pivot_longer(contains(c("change","lead","lag")), names_to = "transform",values_to="water_level",names_transform = ~gsub("_"," ",.x))%>%
  #add the loggers based on their matching station and transformation
  left_join(station_transformations,by=c("station","transform"="mod_names"))%>%
  #remove transformations that don't have a logger match
  filter(!is.na(loggers))%>%
  #add logger elevations and transform water level in NAVD88 to surface water level
  left_join(logger_elv,by=c("loggers"="logger"))%>%
  mutate(surf_depth_5=round(water_level-elevation_navd88_5,2),
         surf_depth_15=round(water_level-elevation_navd88_15,2))#round to hundreth of a meter since dont expect the loggers to have more precise measures than a centimeter





# 3. Format final data sets for analysis ----------------------
# the final logger data sets for analysis are the logger depth time series, monthly flooding frequencies, and station depths extrapolated at loggers
# all should have the logger and site, surf_depth, tide_label, type, monitoring period, datetime=datetime_logger or datetime
# we'll also add a categorical variable signaling uncertainty for different flood depths
  # ground water loggers are uncertain above 0, surface water loggers are uncertain below 0

#### 3a) Logger depth time series ----------------------
# first format the depths from loggers
final_logger_dat <- logger_noaa_join2 %>%
  # select the relevant variables
  dplyr::select(logger, site, surf_depth_5, surf_depth_15, tide_label, type, monitoring_period, NADVpMLLW,elevation_navd88_5,elevation_navd88_15,lat,long,state,
         datetime = datetime_logger) %>%
  # make sure depths are no more precise than 1cm
  mutate(surf_depth_5=round(surf_depth_5,2),
         surf_depth_15=round(surf_depth_15,2))%>%
  mutate(# add a variable indicating if its NOAA data being interpolated at the logger location
         noaa=0,
         # add variable indicating flooded or not
         flooded_5 = ifelse(surf_depth_5>=0, 1, 0),
         flooded_15 = ifelse(surf_depth_15>=0, 1, 0)
         )%>%
  ungroup()


# then format the extrapolated NOAA data at loggers
final_noaa_dat <- station_dat3 %>%
  # select the relevant variables
  dplyr::select(logger=loggers, site, surf_depth_5, surf_depth_15,tide_label, monitoring_period,NADVpMLLW,elevation_navd88_5,elevation_navd88_15,lat,long,state,
         datetime) %>%
  # add logger type
  left_join(final_logger_dat%>%distinct(logger,type),by="logger")%>%
  mutate(# add a variable indicating if its NOAA data being interpolated at the logger location
    noaa=1,
    # add variable indicating flooded or not
    flooded_5 = ifelse(surf_depth_5>=0, 1, 0),
    flooded_15 = ifelse(surf_depth_15>=0, 1, 0))%>%
  ungroup()


# combine logger and noaa extrapolated water level data
final_water_dat<-rbind(final_logger_dat, final_noaa_dat)%>%
# remove years and months from the noaa extrapolated data that are covered by the logger data
  mutate(year=year(datetime),
         month=month(datetime))%>%
  group_by(logger, month, year)%>%
    #gets the month x years with logger and noaa data available
  mutate(remove= any(noaa == 0) & any(noaa == 1))%>%
  ungroup()%>%
    # removes the noaa data from those month x years
  filter(!(noaa==1&remove==T))%>%
# add one more variable with the elevation relative to MLLW
  mutate(elevation_mllw_5=elevation_navd88_5+NADVpMLLW,
         elevation_mllw_15=elevation_navd88_15+NADVpMLLW)%>%#add the offset, it is the difference between MLLW-NAVD (relative to NAVD88 as 0 point)
  dplyr::select(-remove,-NADVpMLLW)
  




#### 3b) NOAA station depth time series at loggers  ----------------------

# get stations linked to loggers
station_transformations2<-left_join(mod_tab,log_locs_station_pair%>%dplyr::select(logger,station),by=c("loggers"="logger"))%>%
  distinct(station,mod_names,loggers)
#for each logger...
loggers<-station_transformations2$logger
  # list to hold each logger result
station_depths_list<-list()
for(i in 1:length(loggers)){
  # get its aligned NOAA data
 station_depths_list[[i]]<- logger_noaa_join3%>%
    filter(logger==loggers[i])
  # if it doesnt have a lag or lead, leave water level as is
  if(station_transformations2[station_transformations2$logger==loggers[i],]$mod_names=="no change"){
    station_depths_list[[i]]<- station_depths_list[[i]]%>%
      dplyr::select(-contains(c("lag","lead")))
  }else{
  # if it does have a lag or lead, replace the water level column with this lag/lead column
    colname<-paste0("water_level_",gsub(" ","_",station_transformations2[station_transformations2$logger==loggers[i],]$mod_names))
    station_depths_list[[i]]<- station_depths_list[[i]]%>%
      mutate(water_level=!!sym(colname))%>%
      dplyr::select(-contains(c("lag","lead")))
  }
}
#combine noaa water levels across loggers
station_depths<-do.call('rbind',station_depths_list)%>%
  dplyr::select(logger,site,water_level,surf_depth_5,surf_depth_15,datetime=datetime_logger,monitoring_period,doy,elevation_navd88_5, elevation_navd88_15,NADVpMLLW,type, tide_label, lat,long,state)

station_depths<-station_depths%>%
  mutate(
    #turn water levels into flood depth
    surf_depth_noaa_5=round(water_level-elevation_navd88_5,2),
    surf_depth_noaa_15=round(water_level-elevation_navd88_15,2),
    # add variable indicating flooded or not
    flooded_5 = ifelse(surf_depth_5>=0, 1, 0),
    flooded_15 = ifelse(surf_depth_15>=0, 1, 0),
    elevation_mllw_5=elevation_navd88_5+NADVpMLLW,
    elevation_mllw_15=elevation_navd88_15+NADVpMLLW)%>%
  ungroup()%>%
  # add one more variable with the elevation relative to MLLW
  dplyr::select(-NADVpMLLW)


# 4. Write final datasets to file -------------------------
# flood depth time series from loggers (extended by NOAA stations in some cases) (too big to write to csv, write as R object)
saveRDS(final_water_dat,paste0(Dir,"Derived Data/04_logger_evaluation_datasets/logger_flood_timeseries.rds"))
# flood class time series at loggers based on NOAA tide station water levels and logger elevations
write.csv(station_depths,paste0(Dir,"Derived Data/03_station_flood_estimates/station_flood_timeseries.csv"),row.names=F)


