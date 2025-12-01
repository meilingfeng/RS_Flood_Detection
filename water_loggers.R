
library(tidyverse) #general data cleaning/tidying 
library(sf) #for handling spatial data
library(lubridate) #for handling dates and times

#Set data directory to the location of the Water_Loggers folder
inDir<-"D:/Dissertation/02_ch_flood_risk_detection/Data/Inputs/"



#Process TCN data from long island sound (Provided by Adam Starke)
#----------------------------------------------------------------------------
# 1. read in data
# location data (this data is in the format of a raw R file- rds file)
pts_tnc<-read_rds(paste0(inDir,"Water_Loggers/NY/raw_data/LI_2019_AStarke/LI_waterLogger_pts_2019_AStarke.rds"))
# the data is stored as a shapefile (an "sf" object)

# water measurements data
water_tnc<-read_rds(paste0(inDir,"Water_Loggers/NY/raw_data/LI_2019_AStarke/waterLevels_2019.rds"))


# 2. Clean and create columns
# get rid of the "SN:" in front of logger IDs
water_tnc2<-water_tnc%>%
  mutate(serialNumb=substr(serialNumb,5,nchar(serialNumb)))

# create date, year, and  time columns from the date-time column
water_tnc3<-water_tnc2%>%
  #Create date by extracting only the first 10 characters (which contain the date)
  # then convert this string of characters into a date object using ymd() from lubridate
  mutate(date=ymd(substr(DateTime,1,10)),
         year=year(date),
         time=substr(DateTime,12,19))

# remove loggers missing data
# identify logger IDs in the locations file that are NOT in the water measurements file
pts_tnc[!(pts_tnc$serialNumb%in%water_tnc3$serialNumb),]$serialNumb
# remove logger locations not in the water measurements file
pts_tnc2<-pts_tnc[pts_tnc$serialNumb%in%water_tnc3$serialNumb,]


# 3. Rename columns and select only those we are interested in
pts_tnc3<-pts_tnc2%>%
  dplyr::select(site=Site, logger=SN, x=lon, y=lat)%>%
  mutate(coord_system="NAD83")

water_tnc4<-water_tnc3%>%
  dplyr::select(site=siteName, logger=serialNumb, date, year, time, depth=waterLevel)%>%
  mutate(unit="m")

# 4. Write outputs to file
st_write(pts_tnc3,paste0(inDir,"Water_Loggers/NY/locations/LI_2019_AStarke_loggerpts.shp"))
write.csv(water_tnc4, paste0(inDir,"Water_loggers/NY/measurements/LI_2019_AStarke_water.csv"), row.names=F)



#Process data from CT (Provided by Franco and Nicolette Nelson)
#-----------------------------------------------------------------

# 1. Read in data
# logger locations
# these locations are in csv format and spread across two different files
pts_frnc<-read.csv(paste0(inDir,"Water_Loggers/CT/raw_data/GM_BB_SC_2021_2024_NNelson/GMM_SC_BB_TLP_Well_Locations.csv"))
pts_frnc2<-read.csv(paste0(inDir,"Water_Loggers/CT/raw_data/GM_BB_SC_2021_2024_NNelson/GMM_Well_Locations.csv"))

# 2. tidy and clean data
# make sure the 2 locations files have the same column variables, then we can merge the tables into one using row bind or "rbind"
pts_frnc<- pts_franc%>%
  # make sure the site names are the same between the two files
  mutate(Site=ifelse(Site=="Great Meadows Marsh\nhummocks","Great Meadows Marsh Hummocks",Site))%>%
  # remove this column since its not in the other data file
  dplyr::select(-OID_)%>%
  # convert the dataframe to a shapefile/sf object
  st_as_sf(coords=c("Easting","Northing"),crs=32618)%>%
  # transform coordinate system in to NAD83 (Lat, Long)
  st_transform(crs=4269)


pts_frnc2<- pts_franc2%>%
  mutate(Well=ifelse(Well.name=="GMM_hum_2", "South","North"),
         Site="Great Meadows Marsh Hummocks",
         Elevation=NA)%>% # can we get this from the lidar data?
  rename(Plot_ID=Well.name)%>%
  st_as_sf(coords=c("Longitude","Latitude"),crs=4269)

# combine the logger locations from different files into one dataset
pts_frnc3<-rbind(pts_frnc,pts_frnc2)


#this appears to be ground water measurements (might be less than a year of surface water in 2024?)
water_frnc<-read.csv(paste0(inDir,"Water_Loggers/CT/raw_data/GM_BB_SC_2021_2024_NNelson/GMM_SC_BB_TLP2021-2024CleanData_DepthToWater.csv"))%>%
  dplyr::select(Year,Site,Well,LoggerDateTime,gw_depth_cm=DTW)%>%
  mutate(Site=ifelse(Site=="Great Meadows Marsh\nhummocks","Great Meadows Marsh Hummocks",Site),
         date=sub("T.*","",LoggerDateTime),
         time=str_sub(sub(".*T","",LoggerDateTime),end=-2))%>%
  # make water measurements relative to NAVD88 by adding the elevation of the loggers
  left_join(st_drop_geometry(pts_frnc),by=c("Site", "Well"))%>%
  mutate(gw_depth_adj_cm=gw_depth_cm+Elevation)%>%
  dplyr::select(-Elevation,-Plot_ID)

#this contains some surface water measurements in 2024 for the GMM hummock loggers
water_frnc2<-read.csv(paste0(inDir,"Water_Loggers/CT/raw_data/GM_BB_SC_2021_2024_NNelson/GMM_Hummocks2022-2024CleanData_GroundAndSurfaceWaterDepth.csv"))%>%
  dplyr::select(Year,Site,Well,LoggerDateTime,sw_depth_cm=SurfaceWaterDepth_cm)%>%
  mutate(date=sub("T.*","",LoggerDateTime),
         time=str_sub(sub(".*T","",LoggerDateTime),end=-2))%>%
  filter(!is.na(sw_depth_cm))
#make relative to NADV88 by adding elevation?

water_frnc3<-left_join(water_frnc,water_frnc2,by=c("Site","Well","LoggerDateTime","Year","date","time"))

st_write(pts_frnc3,paste0(inDir,"Water_Loggers/CT/locations/GMM_GMMhum_SC_BB_21_24_NNelson_loggerpts.shp"))
write.csv(water_frnc3, paste0(inDir,"Water_loggers/CT/measurements/GMM_GMMhum_SC_BB_21_24__NNelson_water.csv"), row.names=F)


#Process Maine data (Scarborough) from Bill Bennett
#-----------------------------------------------------------------------
#1. Read in data
# logger locations
#read in a bunch of files at once with the same file naming pattern. 
# First tell it the folder than contains the files, then the file naming pattern to look for.
pts_bill<-do.call('rbind',
                  map(list.files(path=paste0(inDir,"Water_Loggers/ME/raw_data/Scarb_2019_2024_BBennett"), pattern = "_logger_locations_bbennett.csv$",full.names = T),
                      read.csv))%>%
  st_as_sf(coords=c("Long","Lat"),crs=4269)%>%
  select(logger=Plot_Title)

pts_bill<-read.csv(paste0(inDir,"Water_Loggers/ME/locations/Scarb_23_24_BBennett_loggerpts.csv"))%>%
  st_as_sf(coords=c("x","y"),crs=4269)

# 2. write outputs to file
st_write(pts_bill,paste0(inDir,"Water_Loggers/ME/locations/Scarb_2023_2024_BBennett_loggerpts.shp"),append=FALSE)
# 3. plot the logger locations
plot(pts_bill)


#Process data from DE/NK (Provided by Kaity Ripple)
#-----------------------------------------------------------------
ripple_pts<-read.csv(paste0(inDir,"Water_Loggers/DE_NJ/raw_data/DE_NJ_sites_2023_2025_KRipple/Surface_logger_coordinates_kaitlyn_ripple.csv"))
ripple_pts_NJ<- ripple_pts%>%
  filter(Projection=="NJ State Plane")%>%
  st_as_sf(coords=c("Easting_x_ft","Northing_Y_ft"),crs=3424)%>%
  select(logger=Logger.Name)%>%
  st_transform(crs=4269)

ripple_pts_DE<- ripple_pts%>%
  filter(Projection=="DE State Plane")%>%
  st_as_sf(coords=c("Easting_x_ft","Northing_Y_ft"),crs=2235)%>%
  select(logger=Logger.Name)%>%
  st_transform(crs=4269)

ripple_pts2<-rbind(ripple_pts_NJ,ripple_pts_DE)

# 2. write outputs to file
st_write(ripple_pts2,paste0(inDir,"Water_Loggers/DE_NJ/locations/DE_NJ_2023_2025_KRipple_loggerpts.shp"),append=FALSE)

# 3. plot the logger locations
plot(ripple_pts2)
