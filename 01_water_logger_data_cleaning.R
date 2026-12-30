
library(tidyverse) #general data cleaning/tidying 
library(sf) #for handling spatial data
library(lubridate) #for handling dates and times
library(mapview)
library(readxl)
library(tsibble)

## Script goals  -------------
# converts original water level data and logger location data into a standard format and applies any cleaning needs

#Set data directory to the location of the Water_Loggers folder
inDir<-"D:/Dissertation/02_ch_flood_risk_detection/"

#function to detect date-time format
source("~/Github/UConn_Dissertation/CH2_RS_Flood_Detection/Functions/detect_datetime.R")



## 1. Load water logger data -------------

##### a) Maine -------------
# Scarborough marsh (contact: Bill Bennett) 
  # logger locations
pts_bill<-do.call('rbind',
                  map(list.files(path=paste0(inDir,"Data/Water_Loggers/ME/raw_data/Scarb_2019_2024_BBennett"), pattern = "_logger_locations_bbennett.csv$",full.names = T),
                      read.csv))%>%
  st_as_sf(coords=c("Long","Lat"),crs=4269)%>%
  select(logger=Plot_Title,site)%>%
  mutate(coord_system="NAD83")
mapview::mapview(pts_bill, col.regions = "red")
# remove 20697943_nonesuch since this logger got dislodged during data collection
pts_bill<-pts_bill%>%
  filter(logger!="20697943_nonesuch")

if(!file.exists(paste0(inDir,"Data/Water_Loggers/ME/locations/Scarb_2023_2024_BBennett_loggerpts.shp"))){
st_write(pts_bill,paste0(inDir,"Data/Water_Loggers/ME/locations/Scarb_2023_2024_BBennett_loggerpts.shp"),append=FALSE,delete_layer=T)
}

  # water measurements
scarb_water<-read.csv(paste0(inDir,"Data/Water_Loggers/ME/raw_data/Scarb_2019_2024_BBennett/Scarb_23_24_BBennett_water.csv"))%>%
  mutate(datetime=paste(date,time))



# Rachel Carson NWR (contact: Helen Manning and Kate O'Brian) ** only use the NAVD88 data
  # logger locations
    # note the last 4 of serial number is ID, depth is in meters, location is UTM 19N
    # locations broken into different sites within RCNWR, combine into one layer
if(!file.exists(paste0(inDir,"Data/Water_Loggers/ME/locations/DI_ELDR_FURB_MP_MS_HManning_loggerpts.shp"))){
pts_di<-read.csv(paste0(inDir,"Data/Water_Loggers/ME/raw_data/RCNWR_HManning/Drakes_Island/DI_locations.csv"))%>%
  mutate(coord_system="UTM19N",
         logger= paste0("DI_",Year,"_",substr(logger,nchar(logger)-3,nchar(logger))))%>%
  st_as_sf(coords=c("x","y"),crs=32619)%>%
  select(site,logger,coord_system)%>%
  st_transform(crs=4269)%>%
  filter(!grepl("1674",logger))#remove barometer loggers

mapview::mapview(pts_di, col.regions = "red")

pts_eldr<-read.csv(paste0(inDir,"Data/Water_Loggers/ME/raw_data/RCNWR_HManning/Eldridge/2021_2023_EL_locations.csv"))%>%
  mutate(logger= paste0("ELDR_",Year,"_",substr(logger,nchar(logger)-3,nchar(logger))))%>%
  st_as_sf(coords=c("x","y"),crs=32619)%>%
  select(site,logger,coord_system)%>%
  st_transform(crs=4269)

mapview::mapview(pts_eldr, col.regions = "red")

pts_furb<-read.csv(paste0(inDir,"Data/Water_Loggers/ME/raw_data/RCNWR_HManning/Furbish/2024_2021_FB_locations.csv"))%>%
  mutate(logger= paste0("FURB_",Year,"_",substr(logger,nchar(logger)-3,nchar(logger))))%>%
  st_as_sf(coords=c("x","y"),crs=32619)%>%
  select(site,logger,coord_system)%>%
  st_transform(crs=4269)

mapview::mapview(pts_furb, col.regions = "red")

pts_mp<-read.csv(paste0(inDir,"Data/Water_Loggers/ME/raw_data/RCNWR_HManning/Marshall Point/MP_2022_2024_locations.csv"))%>%
  st_as_sf(coords=c("x","y"),crs=32619)%>%
  select(site,logger,coord_system)%>%
  st_transform(crs=4269)

mapview::mapview(pts_mp%>%filter(grepl("2022",logger)), col.regions = "red")+
  mapview::mapview(pts_mp%>%filter(!grepl("2022",logger)), col.regions = "blue")

pts_ms<-read.csv(paste0(inDir,"Data/Water_Loggers/ME/raw_data/RCNWR_HManning/Mile South/MS_2022_2024_locations.csv"))%>%
  st_as_sf(coords=c("x","y"),crs=4326)%>%
  select(site,logger,coord_system)%>%
  st_transform(crs=4269)

mapview::mapview(pts_ms, col.regions = "red")
    #logger 1676 missing water data, removed in excel

    # write combined layer to file if it doesnt already exist
manning_pts<-do.call('rbind',list(pts_di,pts_eldr,pts_furb,pts_mp,pts_ms))
mapview::mapview(manning_pts, col.regions = "red")

st_write(manning_pts,paste0(inDir,"Data/Water_Loggers/ME/locations/DI_ELDR_FURB_MP_MS_HManning_loggerpts.shp"),append=FALSE,delete_layer=T)
}else{
manning_pts<-st_read(paste0(inDir,"Data/Water_Loggers/ME/locations/DI_ELDR_FURB_MP_MS_HManning_loggerpts.shp"))
}

  # water measurements
    # MP 1671 and 1672 are surface wells.
    # toss DI and furbish 2021 data, the depths do not appear to be calculated correctly (NAVD depth is smaller than surface depth)
rcnwr_file_names<-c("Drakes_Island","Eldridge", "Furbish","Marshall Point","Mile South")
rcnwr_site_names<-c("Drake's Island", "Eldridge","Furbish","Marshall Point", "Mile South")
rcnwr_out_names<-c("DI","ELDR","FURB","MP","MS")

# a list to hold the list of dataframes for each site
water_manning_all<-list()
    # format data if not already done
if(!file.exists(paste0(inDir,"Data/Water_Loggers/ME/measurements/MS_HManning_water.csv"))){
for(i in 1:length(rcnwr_file_names)){
    # the all water data folders contain just water loggers, not barometers
  water_manning_csv<-map(list.files(path=paste0(inDir,"Data/Water_Loggers/ME/raw_data/RCNWR_HManning/",rcnwr_file_names[i],"/All_water_data"), pattern = ".csv$",full.names = T),
                         read.csv)
  water_manning_xl<- map(list.files(path=paste0(inDir,"Data/Water_Loggers/ME/raw_data/RCNWR_HManning/",rcnwr_file_names[i],"/All_water_data"), pattern = ".xlsx$",full.names = T),
                         read_excel)
  water_manning<-c(water_manning_csv,water_manning_xl)
  water_manning2<-map(water_manning,function(x){
    names(x)[names(x)%in%c("depth_mNAVD88","depth_mNADV88")]<-"depth"
    if(!"depth"%in%names(x)){#if there is no NAVD88 depth column, fill with NAs
      x<-mutate(x,depth=NA)
    }
    x%>%
      dplyr::select(logger=serial_number,datetime,depth,data_year)%>%
      mutate(logger= paste0(rcnwr_out_names[i],"_",data_year,"_",substr(logger,nchar(logger)-3,nchar(logger))),
             site=rcnwr_site_names[i],
             unit="m",
             GMT_adj=0)%>%#check
      filter(!is.na(depth))#empties logger dfs without NADV88 depths
  })
  water_manning3<-Filter(function(x) nrow(x)>0, water_manning2) #removes empty logger dfs that are missing NAVD88 depths
  
  water_manning4<-do.call('rbind',water_manning3)
  
  #if the site has NADV88 data, write to file
  if(!is.null(water_manning4)){
  write.csv(water_manning4,paste0(inDir,"Data/Water_Loggers/ME/measurements/",rcnwr_out_names[i],"_HManning_water.csv"),row.names=F)
  }
  water_manning_all[[i]]<-water_manning4
}
  #remove sites without logger data from the list
  water_manning_all<-water_manning_all[!sapply(water_manning_all,is.null)]
}else{
water_manning_all<-map(list.files(paste0(inDir,"Data/Water_Loggers/ME/measurements"),pattern="_HManning_water.csv$",full.names=T), read.csv)
}



##### b) New Hampshire -------------
# Fairhill (Contact: Grant McKown)
  # water measurements
mckown_water<-read.csv(paste0(inDir,"Data/Water_Loggers/NH/raw_data/FH_2023_GMcKown_waterdata.csv"))%>%
  rename(datetime=Date.Time)%>%
  pivot_longer(cols = 2:7, names_to = "logger", values_to = "depth")%>%
  mutate(site="Fairhill",
         unit="m")
if(!file.exists(paste0(inDir,"Data/Water_Loggers/NH/measurements/FH_2023_GMcKown_water.csv"))){
write.csv(mckown_water,paste0(inDir,"Data/Water_Loggers/NH/measurements/FH_2023_GMcKown_water.csv"),row.names = F)
}

  # logger locations
mckown_pts<-read.csv(paste0(inDir,"Data/Water_Loggers/NH/locations/FH_2023_GMcKown_locations.csv"))%>%
  st_as_sf(coords=c("x","y"),crs=4326)%>%
  st_transform(crs=4269)

mapview::mapview(mckown_pts, col.regions = "red")
if(!file.exists(paste0(inDir,"Data/Water_Loggers/NH/locations/FH_GMcKown_loggerpts.shp"))){
st_write(mckown_pts,paste0(inDir,"Data/Water_Loggers/NH/locations/FH_GMcKown_loggerpts.shp"),append=FALSE)
}


##### c) Connecticut -------------
# Salt Meadow Marsh (Contact: Jonah Saitz)
  # water measurements
smm_water<-read.csv(paste0(inDir,"Data/Water_Loggers/CT/raw_data/SBM_WQKcove_2023_2024_JSaitz/SMM_23_24_JSaitz_water.csv"))%>%  
  rename(datetime=date)

  #logger locations
smm_pts<-read.csv(paste0(inDir,"Data/Water_Loggers/CT/locations/SMM_23_24_JSaitz_loggerpts.csv"))%>%
  st_as_sf(coords=c("x","y"),crs=4269)
if(!file.exists(paste0(inDir,"Data/Water_Loggers/CT/locations/SMM_23_24_JSaitz_loggerpts.shp"))){
st_write(smm_pts,paste0(inDir,"Data/Water_loggers/CT/locations/SMM_23_24_JSaitz_loggerpts.shp"),append=F)
}



# WQK (Contact: Jonah Saitz)
  # water measurements 
wqk_water<-read.csv(paste0(inDir,"Data/Water_Loggers/CT/raw_data/SBM_WQKcove_2023_2024_JSaitz/WQK_2024_HOBO_LOGGER_DATA_FINAL.csv"))%>%
  rename(depth = Water_Level_Ft_NAVD88,datetime=Date_Time_EDT)%>%
  mutate(logger=sub(".*_", "", Plot_Title),
         site="WQK",
         unit="feet")
if(!file.exists(paste0(inDir,"Data/Water_Loggers/CT/measurements/WQK_24_JSaitz_water.csv"))){
write.csv(wqk_water, paste0(inDir,"Data/Water_loggers/CT/measurements/WQK_24_JSaitz_water.csv"), row.names=F)
}

  # logger locations
wqk_pts<-read.csv(paste0(inDir,"Data/Water_loggers/CT/locations/WQK_24_JSaitz_loggerpts.csv"))%>%
  st_as_sf(coords=c("x","y"),crs=4269)%>%
  rename(logger=Plot_Title)
if(!file.exists(paste0(inDir,"Data/Water_Loggers/CT/locations/WQK_24_JSaitz_loggerpts.shp"))){
st_write(wqk_pts,paste0(inDir,"/Water_loggers/CT/locations/WQK_24_JSaitz_loggerpts.shp"),append=F)
}



#Great Meadows Marsh, Suice Creek, Bride Brook (contact: Franco Gigliotti and Nicolette Nelson)- only use TLP ground water. Surface is not accurate and hummocks dont have navd88.
  # logger locations
    # these locations are in csv format and spread across two different files
pts_frnc<-read.csv(paste0(inDir,"Data/Water_Loggers/CT/raw_data/GM_BB_SC_2021_2024_NNelson/GMM_SC_BB_TLP_Well_Locations.csv"))
pts_frnc2<-read.csv(paste0(inDir,"Data/Water_Loggers/CT/raw_data/GM_BB_SC_2021_2024_NNelson/GMM_Hummocks_Well_Locations.csv"))

    # make sure the 2 locations files have the same column variables, then we can merge the tables into one using row bind or "rbind"
pts_frnc<- pts_frnc%>%
    # make sure the site names are the same between the two files
  mutate(site=case_when(
    grepl("Great Meadows",Site)~"GMM_TLP",
    grepl("Bride",Site)~"BB_TLP",
    grepl("Sluice",Site)~"SC_TLP"),
    logger=case_when(
      site=="BB_TLP" & Well=="South" ~ "BB_TLP_S",
      site=="BB_TLP" & Well=="North" ~ "BB_TLP_N",
      site=="GMM_TLP" & Well=="South" ~ "GMM_TLP_S",
      site=="GMM_TLP" & Well=="North" ~ "GMM_TLP_N",
      site=="SC_TLP" & Well=="South" ~ "SC_TLP_S",
      site=="SC_TLP" & Well=="North" ~ "SC_TLP_N"
    ),
    coord_system="NAD83")%>%
      # remove this column since its not in the other data file
  dplyr::select(-OID_, -Plot_ID, -Well,-Site)%>%
      # convert the dataframe to a shapefile/sf object
  st_as_sf(coords=c("Easting","Northing"),crs=32618)%>%
      # transform coordinate system in to NAD83 (Lat, Long)
  st_transform(crs=4269)

pts_frnc2<- pts_frnc2%>%
  mutate(logger=ifelse(Well.name=="GMM_hum_2", "GMM_HUM_S","GMM_HUM_N"),#Well
         site="GMM",#"Great Meadows Marsh Hummocks",
         #Elevation=NA # can we get this from the lidar data?
         coord_system="NAD83",
         Elevation=NA)%>% 
  #rename(Plot_ID=Well.name)%>%
  dplyr::select(-Well.name)%>%
  st_as_sf(coords=c("Longitude","Latitude"),crs=4269)

    # combine the logger locations from different files into one dataset
pts_frnc3<-rbind(pts_frnc,pts_frnc2)
if(!file.exists(paste0(inDir,"Data/Water_Loggers/CT/locations/GMM_BB_SC_25_NNelson_loggerpts.shp"))){
st_write(pts_frnc3%>%dplyr::select(-Elevation),paste0(inDir,"Data/Water_Loggers/CT/locations/GMM_BB_SC_25_NNelson_loggerpts.shp"),append=F)
}

  # ground water measurements - new data from Nicolete in 2026 contains TLP and Hummock loggers
water_frnc<-read.csv(paste0(inDir,"Data/Water_Loggers/CT/raw_data/GM_BB_SC_2021_2024_NNelson/LISSTLP2021-2025CleanData_DepthToWater.csv"))%>%
  dplyr::select(site=Site,Well,LoggerDateTime,depth=DTW)%>%
    # create standard site and logger names that match location data
  mutate(site=case_when(
    grepl("Great Meadows Marsh$",site)~"GMM_TLP",
    grepl("hummocks$",site)~"GMM_HUM",
    grepl("Bride",site)~"BB_TLP",
    grepl("Sluice",site)~"SC_TLP"),
    logger=case_when(
      site=="BB_TLP" & Well=="South" ~ "BB_TLP_S",
      site=="BB_TLP" & Well=="North" ~ "BB_TLP_N",
      site=="GMM_TLP" & Well=="South" ~ "GMM_TLP_S",
      site=="GMM_TLP" & Well=="North" ~ "GMM_TLP_N",
      site=="GMM_HUM" & Well=="South" ~ "GMM_HUM_S",
      site=="GMM_HUM" & Well=="North" ~ "GMM_HUM_N",
      site=="SC_TLP" & Well=="South" ~ "SC_TLP_S",
      site=="SC_TLP" & Well=="North" ~ "SC_TLP_N"
    ),
    # create a date time object
    date=sub("T.*","",LoggerDateTime),
    time=str_sub(sub(".*T","",LoggerDateTime),end=-2),
    datetime=paste(date,time)
  )

    # make water measurements relative to NAVD88 by adding the elevation of the loggers
water_frnc2<-water_frnc%>%
  left_join(st_drop_geometry(pts_frnc3),by=c("site", "logger"))%>%
  mutate(depth=ifelse(!is.na(Elevation),(depth/100)+Elevation,depth/100),#convert depths to m first to match elevation units
         unit="m")%>%
    # remove data that has not been converted to NAVD88 (can't generalize to other areas)
  filter(!is.na(Elevation))

    # add time zone
water_frnc2<-water_frnc2%>%
  mutate(GMT_adj=5) #check

if(!file.exists(paste0(inDir,"Data/Water_Loggers/CT/measurements/GMM_BB_SC_25_NNelson_water.csv"))){
write.csv(water_frnc2, paste0(inDir,"Data/Water_loggers/CT/measurements/GMM_BB_SC_25_NNelson_water.csv"), row.names=F)
}


##### d) Rhode Island -------------
# Sites Narrow River, Ninigret, Quonnie, Sachuest Point (Contact: Kenny Raposa)
  # water measurements
raposa_file_names<-c("Narrow", "Ninigret", "Quonnie","Sachuest")

raposa_water_list<-list()
  #for each site...
for (i in 1:length(raposa_file_names)){
  #read in logger data
  raposa_file_list <- list.files(path=paste0(inDir,"Data/Water_Loggers/RI/raw_data/",raposa_file_names[i]), pattern = ".csv$",full.names = T)
  
  raposa_water<-map(raposa_file_list, read.csv)
  
  # format the list of logger datasets per site...
  raposa_water2<-list()
  for (j in 1:length(raposa_file_list)){
    raposa_water2[[j]]<-raposa_water[[j]]%>%
      mutate(site=raposa_file_names[i],
             logger=str_extract(raposa_file_list[[j]], paste0("(?<=",raposa_file_names[i],"/).+?(?=\\.csv)")),
             GMT_adj=4,
             unit="m")%>%
      filter(!is.na(depth))
  }
  # combine all loggers per site into 1 df
  raposa_water_list[[i]]<-do.call('rbind',raposa_water2)
}

  # logger points
raposa_pts<-read.csv(paste0(inDir,"Data/Water_Loggers/RI/raw_data/NR_QUON_NIN_SP_Locations.csv"))%>%
  st_as_sf(coords=c("x","y"),crs=4326)%>%
  st_transform(crs=4269)
mapview::mapview(raposa_pts, col.regions = "red")   

if(!file.exists(paste0(inDir,"Data/Water_Loggers/RI/locations/NR_QUON_NIN_SP_2025_KRaposa_loggerpts.shp"))){
st_write(raposa_pts,paste0(inDir,"Data/Water_Loggers/RI/locations/NR_QUON_NIN_SP_2025_KRaposa_loggerpts.shp"),append=FALSE)
}



##### e) New York -------------
# Long Island Sound sites (Contact: Adam Starke) (rds files)
  # water measurements
li_water<-read_rds(paste0(inDir,"Data/Water_Loggers/NY/raw_data/LI_2019_AStarke/LI_waterLevels_2019_AStarke.rds"))%>%
  # get rid of the "SN:" in front of logger IDs
  mutate(serialNumb=substr(serialNumb,5,nchar(serialNumb)))%>%
  # Rename columns and select only those we are interested in
  dplyr::select(site=siteName, logger=serialNumb, datetime=DateTime, depth=waterLevel)%>%
  #align site names to match point location data 
  mutate(site=case_when(
    grepl("Thorne",site)~"Thorne Preserve",
    grepl("Accabonac",site)~"Accabonac",
    TRUE ~ site
  ))%>%
  #(Cedar Beach site is not in location data)
  filter(site!="Cedar Beach")%>%
  #add additional variables
  mutate(unit="m",
         #already in UTC TZ
         GMT_adj=0,
         logger=paste0(substr(site,start = 1,stop = 4),"_",logger))
  # logger points
li_pts<-read_rds(paste0(inDir,"Data/Water_Loggers/NY/raw_data/LI_2019_AStarke/LI_waterLogger_pts_2019_AStarke.rds"))%>%
  # Rename columns and select only those we are interested in
  dplyr::select(site=Site, logger=SN, x=lon, y=lat)%>%
  mutate(coord_system="NAD83")%>%
  #(Greensedge and Indian Island sites are not in water data)
  filter(!site%in%c("Greensedge","Indian Island"))%>%
  mutate(logger=paste0(substr(site,start = 1,stop = 4),"_",logger))
mapview::mapview(li_pts, col.regions = "red")


  # remove logger locations missing water data and vice vera
    # identify logger IDs in the locations file that are NOT in the water measurements file
li_pts[!(li_pts$logger%in%li_water$logger),]$logger
unique(li_water[!(li_water$logger%in%li_pts$logger),]$logger)
    # remove logger locations not in the water measurements file
li_pts2<-li_pts[li_pts$logger%in%li_water$logger,]
    # remove logger measurements not in the logger locations file
li_water2<-li_water[li_water$logger%in%li_pts$logger,]

li_water2<-as.data.frame(li_water2)%>%
  mutate(datetime=format(datetime, "%Y-%m-%d %H:%M:%S"))

# Write outputs to file
if(!file.exists(paste0(inDir,"Data/Water_Loggers/NY/locations/LI_2019_AStarke_loggerpts.shp"))){
st_write(li_pts2,paste0(inDir,"Data/Water_Loggers/NY/locations/LI_2019_AStarke_loggerpts.shp"),append = F)
write.csv(li_water2, paste0(inDir,"Data/Water_loggers/NY/measurements/LI_2019_AStarke_water.csv"), row.names=F)
}




# Sites High meadows, Lido, OMNSA, Cuba, South Line, East Meadow, NGS (Contact: Karolina Vera, Town of Hempstead)
  # one logger per site, multiple csv files for different monitoring periods at each logger site
  # excluding data without TZ specified (pre-2022)

  # location data 
vera_pts<-st_read(paste0(inDir,"Data/Water_Loggers/NY/raw_data/LI_2019_2025_KVera/Locations_updated/Locations.shp"))
mapview::mapview(vera_pts, col.regions = "red") 

    # drop the air and pressure loggers
vera_pts2<-vera_pts%>%
  filter(Name!="Air Pressure")%>%
    # standardize site names
  mutate(site=case_when(
    grepl("Lido", Name)~"Lido",
    grepl("Green",Name)~"North Green Sedge",
    grepl("East",Name)~"East Meadow",
    grepl("High",Name)~"High Meadow",
    grepl("MNSA",Name)~"OMNSA",
    grepl("Cuba",Name)~"Cuba",
    grepl("South",Name)~"South Line"
  ),
  logger=site,
  coord_system="WGS84")%>%
  dplyr::select(site, logger,coord_system)%>%
  st_transform(crs=4269)
if(!file.exists(paste0(inDir,"Data/Water_Loggers/NY/locations/LI_19_25_KVera_loggerpts.shp"))){
st_write(vera_pts2,paste0(inDir,"Data/Water_Loggers/NY/locations/LI_19_25_KVera_loggerpts.shp"),append=F)
}

  # water measurements data
  # * high meadow has a weird time stamp that is duplicated on 2022-8-18, only one that isn't 15min interval, removed
in_names<-c("High Meadow", "Lido", "OMNSA","East Meadow", "North Green Sedge","Cuba", "South Line")
out_names<-c("HM", "Lido", "OMNSA","EM", "NGS","CUBA", "SL")

  #list to hold combined dfs for each site
vera_water<-list()

for(i in 1:length(in_names)){
  vera_file_list<-unlist(map(paste0(inDir,"Data/Water_Loggers/NY/raw_data/LI_2019_2025_KVera/",in_names[i],"/"),~list.files(.,pattern = ".csv$",full.names=T)))

  vera_water_list<-map(vera_file_list, read_csv)
  
  vera_water_list<-map(vera_water_list,function(x){
    #some files have the date time column named datetime, others have Date Time, this handles both names and then standardizes the names. cant edit in excel or it messes up the data
    dt_col <- intersect(c("datetime", "Date Time"), names(x))
    names(x)[names(x) == dt_col] <- "datetime"
    y<-x%>%
      mutate(site=in_names[i],
           logger=in_names[i],
           unit="m"
           )%>%
      rename(depth=elevation_NAVD88meters)%>%
      dplyr::select(site,logger,datetime,unit,depth,GMT_adj)
    return(y)
    
  })
  
  vera_water[[i]]<-do.call('rbind',vera_water_list)%>%
    filter(!is.na(depth))
}

 

# Sites Caumsett and Crab meadow (Contact: J Saitz)
  # logger locations
caum_crbm_pts<-read.csv(paste0(inDir,"Data/Water_loggers/NY/locations/caum_crbm_wadrm_JSaitz_loggerpts.csv"))%>%
  st_as_sf(coords=c("x","y"),crs=4269)%>%
  filter(site!="WADRM")#Wading river has coord errors
mapview::mapview(caum_crbm_pts, col.regions = "red") 
if(!file.exists(paste0(inDir,"Data/Water_loggers/NY/locations/caum_crbm_wadrm_JSaitz_loggerpts.shp"))){
st_write(caum_crbm_pts,paste0(inDir,"Data/Water_loggers/NY/locations/caum_crbm_wadrm_JSaitz_loggerpts.shp"),append=F)
}

  # water measurements
water_caum<-read.csv(paste0(inDir,"Data/Water_Loggers/NY/raw_data/Caum_CRBM_WADRM_2023_2025_JSaitz/Caumsett_2023_HOBOData_reformat.csv"))

water_crbm<-read.csv(paste0(inDir,"Data/Water_Loggers/NY/raw_data/Caum_CRBM_WADRM_2023_2025_JSaitz/WADRM_CRBM_HOBOData_reformat.csv"))%>%
  filter(site!="WADRM")
water_caum_crbm<-rbind(water_caum,water_crbm)

if(!file.exists(paste0(inDir,"Data/Water_loggers/NY/measurements/CRBM_WADRM_CAUM_23_25_JSaitz_water.csv"))){
write.csv(water_caum_crbm, paste0(inDir,"Data/Water_loggers/NY/measurements/CRBM_WADRM_CAUM_23_25_JSaitz_water.csv"), row.names=F)
}


##### f) Delware and New Jersey -------------
#sites from Kaity Ripple (USFWS)
  # water measurements data (All in EDT time)

ripple_file_list<-unlist(map(paste0(inDir,"Data/Water_Loggers/DE_NJ/raw_data/DE_NJ_sites_2023_2025_KRipple"),~list.files(.,pattern = ".csv$",full.names=T)))
    # drop the locations file
ripple_water_list<-map(ripple_file_list[-length(ripple_file_list)],read.csv)
ripple_water_list2<-map(ripple_water_list,function(x){
  y<-x%>%
    rename(logger=Logger,depth=Sensor_Depth,datetime=Date_Time)%>%
    mutate(site=sub("_.*$", "", logger),
           unit="m")%>%
    mutate(site=ifelse(site=="Surface","Lighthouse Center",site))%>%
    dplyr::select(site,logger,datetime,depth,unit,GMT_adj)
  return(y)
  
})
ripple_water_list3<-ripple_water_list2[-7]#dropped cedar pool since values seem too stable?
ripple_water<-do.call('rbind',ripple_water_list3)
if(!file.exists(paste0(inDir,"Data/Water_loggers/DE_NJ/measurements/DE_NJ_23_25_KRipple_water.csv"))){
write.csv(ripple_water, paste0(inDir,"Data/Water_loggers/DE_NJ/measurements/DE_NJ_23_25_KRipple_water.csv"), row.names=F)
}

  # location data
ripple_pts<-read.csv(ripple_file_list[length(ripple_file_list)])%>%
  select(site=Site,logger=Logger_Name,x=Easting_x_ft,y=Northing_Y_ft,coord_system=Projection)
ripple_pts_nj<-ripple_pts%>%
  filter(coord_system=="NJ State Plane")%>%
  st_as_sf(coords=c("x","y"),crs=3424)%>%
  st_transform(crs=4269)

ripple_pts_de<-ripple_pts%>%
  filter(coord_system=="DE State Plane")%>%
  st_as_sf(coords=c("x","y"),crs=2235)%>%
  st_transform(crs=4269)

ripple_pts2<-rbind(ripple_pts_nj,ripple_pts_de)
mapview::mapview(ripple_pts2, col.regions = "red")
if(!file.exists(paste0(inDir,"Data/Water_loggers/DE_NJ/locations/DE_NJ_2023_2025_KRipple_loggerpts.shp"))){
st_write(ripple_pts2,paste0(inDir,"Data/Water_Loggers/DE_NJ/locations/DE_NJ_2023_2025_KRipple_loggerpts.shp"),append=FALSE)
write.csv(ripple_pts,paste0(inDir,"Data/Water_Loggers/DE_NJ/locations/DE_NJ_2023_2025_KRipple_loggerpts.csv"))
}





## 2. Format water data for analysis -------------

# Combine all the water datasets into a list to process
t<-c(list(scarb_water, mckown_water, smm_water, wqk_water, water_frnc2, li_water2, water_caum, water_crbm), 
     water_manning_all, 
     raposa_water_list, vera_water, ripple_water_list3)

#for each dataset
formatted_dat_list<-list()
for(i in 1:length(t)){

#### a) Remove any time-steps or loggers missing water depths -------------
dat<-t[[i]]%>%
  filter(!is.na(depth))


#### b) Standardize variables -------------
dat2<-dplyr::select(dat, site, logger, datetime, depth, unit, GMT_adj)


#### c) Format datetime object -------------
  # detect date time format
fmt<-detect_format(dat$datetime)
  # convert to datetime object in UTC
dat3<-dat2%>%
  # create date time object in UTC (add adjustment if times are in EST or EDT)
  mutate(datetime=parse_date_time(datetime, orders = fmt, tz="UTC") + dhours(GMT_adj))%>%
  dplyr::select(-GMT_adj)

  # check for any TS issues
    # Did the dates parse correctly?
      # Look for any years outside study period (2016-2025)
if(nrow(mutate(dat3, year=year(datetime))%>%
  filter(year>2026|year<2016))>0){
  print(paste("Parsing issue: Bad year, for index", i))
  break
}

  # Are there multiple monitoring periods that should be distinguished?
    # Look for gaps greater than 12 hrs since this would miss one of the 2x daily cycles
      # Calculate temporal resolution
dat4<-dat3%>%
  arrange(site,logger,datetime)%>%
  group_by(site,logger)%>%
  mutate(int_length=as.numeric(difftime(datetime, lag(datetime), units = "mins")))%>%
  ungroup()%>%
        #remove the first obs in the TS, doesn't have a lag
  filter(!is.na(int_length))

    # if intervals exceed more than 12 hours, mark as separate monitoring periods (since that will have missed one of the daily tide cycles)
if(nrow(filter(dat4, int_length>720))){
  
  dat4<-dat4%>%
    arrange(site,logger,datetime)%>%
    group_by(site,logger)%>%
    mutate(monitoring_period = cumsum(int_length>720))%>%#cumsum makes a running count of periods since it tallies the 1's each time the int_length threshold is exceeded
    #remove first step in time series
    filter(!(int_length>720))%>%
    ungroup()
  
  print(paste("Marking discontinuous time series for index", i))
        
    # otherwise, mark at a single monitoring period
}else{
  dat4<-dat4%>%
    arrange(site,logger,datetime)%>%
    group_by(site,logger)%>%
    mutate(monitoring_period = 0)%>%
    ungroup()
}

    # are there gaps (less than 2hrs but greater than recording interval) in the monitoring periods?
      # Look for intervals larger than the median recording interval. All dataset medians should be 15 min or less.
dat5<-dat4%>%
  group_by(site, logger, monitoring_period)%>%
  mutate(step = median(int_length))%>%
      # Remove any monitoring periods with temporal resolutions equal or greater than an hour
  filter(!step>=60)
      # fill any remaining gaps within periods with NAs
if(nrow(filter(dat5, int_length>step))>0){
  print(paste("Filling gaps in index", i))
  
  dat5<- dat5%>%
        # complete() fills with NAs
    complete(
      datetime = seq(min(datetime), max(datetime), by = paste(as.numeric(unique(step), "mins"), "mins"))
    ) %>%
      # add interval lengths to filled NA values that were added to the time series
    mutate(int_length=ifelse(is.na(int_length),median(int_length,na.rm=T),int_length),
           step=ifelse(is.na(step),median(int_length,na.rm=T),step))%>%
    ungroup()
  
}else{
  dat5<-dat5%>%
    ungroup()
}

    # Are there duplicate time steps? (check before the next step since this removes "0" interval differences)
if(nrow(duplicates(dat5, key = logger, index = datetime))>0){
  print(paste("Removing duplicates found for index", i))
  dat6<-dat5%>%
    group_by(site,logger)%>%
    distinct(datetime, .keep_all = T)%>%
    ungroup()
}else{
  dat6<-dat5
}

    # Another way to detect parsing issues is when tiny intervals are present 
    # SMM, and Cattus and Supwana have a handful of times that are slightly off the normal intervals for the datasets, ignore for now
    # also a couple time jumps and off interval times in dix_hyfi, ignore
if((nrow(filter(dat6, int_length<step))>0 & !i%in%c(3,37,29,48)) | min(dat5$step)<1){
  print(paste("Parsing issue: Small intervals, for index", i))
  break
}


formatted_dat_list[[i]]<-dat6
}

form_dat<-do.call('rbind',formatted_dat_list)


#### d) Format logger-remote sensing join variables -------------
form_dat2<-form_dat%>%
  # create time intervals to join with RS data
  mutate(doy=yday(datetime),
         month=month(datetime))

#### e) Standardize depth units (m) across the logger data -------------
form_dat2<-form_dat2%>%
  # g. convert to meters if units are in feet or cm
  mutate(depth2=case_when(
    unit%in%c("feet","ft")~ depth/3.2808, 
    unit%in%c("cm")~ depth/100,
    TRUE~ depth),
    unit="m")


saveRDS(form_dat2,paste0(inDir,"Derived Data/Cleaned_water_logger_data/all_water_logger_depth_data.rds"))
write.csv(form_dat2,paste0(inDir,"Derived Data/Cleaned_water_logger_data/all_water_logger_depth_data.csv"),row.names=F)
