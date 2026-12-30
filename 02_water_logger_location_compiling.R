library(tidyverse) #general data cleaning/tidying 
library(sf) #for handling spatial data
library(terra)
library(exactextractr)
library(lubridate) #for handling dates and times
library(mapview)

#Set data directory to the location of the Water_Loggers folder
Dir<-"D:/Dissertation/02_ch_flood_risk_detection/"

# 1. Load supplemental open water data ---------------------------------
# Pekel et al permanent surface water rasters (how often a Landsat pixel was flooded between 1984-2024)
#pekel1<-rast(paste0(Dir,"Data/Pekel_water_raster/water_occurrence_80W_40N_v1_5_2024.tif"))#southern half of study region
#pekel2<-rast(paste0(Dir,"Data/Pekel_water_raster/water_occurrence_80W_50N_v1_5_2024.tif"))#northern half of study region

# National wetland inventory polygons (2024) for estuarine emergent and shrub scrub marsh dissolved for Maine-Virginia
nwi<-st_read(paste0(Dir,"Data/NWI/Northeast_E2_EM_SS_Wetlands_dissolve.shp"))



# 2. Combine logger locations data --------------------------------
state<-c("DE_NJ","NY","CT","RI","NH","ME")
shp_list<-list()
for(i in 1:length(state)){
shp_list[[i]]<-do.call('rbind',map(list.files(path=paste0(Dir,"Data/Water_Loggers/",state[i],"/locations/"), pattern = ".shp$",full.names = T),
                                   function(x){
                                     y<-st_read(x)
                                     
                                     if(st_crs(y)$epsg!=4269){
                                       y<-st_transform(y, crs = 4269)
                                     }
                                     
                                     y<-dplyr::select(y,site,logger,crd_sys)
                                     
                                     return(y)
                                   }))
}

shp_all<-do.call('rbind',shp_list)
mapview::mapview(shp_all, col.regions = "red")



# 3. filter out loggers that arent centered on the marsh platform --------------------------------
# Determine whether to remove loggers based on: 

logger_buff<-st_buffer(shp_all,15)

# 1) Whether the logger falls within estuarine emergent marsh 
idx <- st_intersects(st_transform(shp_all,st_crs(nwi)), nwi)   
shp_all$nwi <- lengths(idx) > 0

# 2) If it does not, whether there is marsh in more than 50% of its 15m buffer 
ints <- st_intersection(st_transform(logger_buff,st_crs(nwi)), nwi)
nwi_frac <- ints %>%
  dplyr::mutate(
    area_inside = st_area(geometry),
    area_orig   = st_area(logger_buff[match(logger, logger_buff$logger), ]),
    frac_inside = round(as.numeric(area_inside / area_orig),2)
  )%>%
  filter(frac_inside>=0.5)
  # flag as T if >=50% marsh in buffer
shp_all$nwi_frac<-shp_all$logger%in%nwi_frac$logger


# filter out NWI==F and nwi_frac==F (not overlapping marsh and less than 50% marsh within 30m) 
  # After plotting, Quon_SP_-27, MP_2024_8083, FURB_2024_1670, MS_2022_1673, MS_2024_1673, MS_2022_1677, MS_20232_1801,
  # MS_2023_1674, MS_2023_1670, MS_2023_4831, MS_2023_1672 should NOT be dropped
  # Thor_10960735, 20697945-Cascade-Salt101224, "ELDR_2023_8080","ELDR_2023_1677","MS_2022_1670","20697943-USBlackptRd" should be dropped

shp_all_non_openwater<-shp_all%>%
  filter(!((nwi==F&nwi_frac==F)|logger%in%c("Thor_10960735","ELDR_2023_1677","MS_2022_1670","20697945-Cascade-Salt101224",
                                            "ELDR_2023_8080","20697943-USBlackptRd")) |
           logger%in%c("Quon_SP_-27", "MP_2024_8083", "FURB_2024_1670", "MS_2022_1673", 
                       "MS_2024_1673", "ELDR_2023_4831", "FURB_2024_8083","ELDR_2023_1670","DI_2023_1803","DI_2024_8085"))
  # removes 37 loggers in or near open water, leaves 172 for analysis
dropped<-shp_all[!shp_all$logger%in%shp_all_non_openwater$logger,]
mapview::mapview(dropped, col.regions = "red")+
  mapview::mapview(shp_all_non_openwater, col.regions = "green")



# 4. Write logger locations to file -----------------------------------------
st_write(shp_all,paste0(Dir,"Derived Data/01_Cleaned_water_logger_data/all_logger_locations.shp"),append=F)
st_write(shp_all_non_openwater,paste0(Dir,"Derived Data/01_Cleaned_water_logger_data/all_logger_locations_openwater_removed.shp"),append=F)

# add a csv file with additional metadata on loggers (Coordinates, state, elevation)
shp_all_non_openwater<-shp_all_non_openwater%>%
  mutate(lat=st_coordinates(shp_all_non_openwater)[,"Y"],
         long=st_coordinates(shp_all_non_openwater)[,"X"],
         state=case_when(
           site%in%c("Prime Hook","Cedar Creek","Mispillion","Murderkill","Buckaloo","Port Mahon")~"DE",
           site%in%c("Supawna Meadows","Dix","Dennis Creek", "ATT","Lighthouse Center","Cattus Island")~"NJ",
           site%in%c("CRBM","Lawrence Marsh","North Green Sedge","East Meadow","OMNSA","Lido","High Meadow","Cuba","South Line","Thorne Preserve",
                     "Pine Neck","Hubbard Creek","Accabonac","Mashomack Point","Bass Creek", "Caumsett")~"NY",
           site%in%c("GMM","GMM_TLP","SC_TLP","Salt Meadow Marsh","BB_TLP","BB_TLP","WQK")~"CT",
           site%in%c("Sachuest","Quonnie","Ninigret","Narrow")~"RI",
           site%in%c("Fairhill")~"NH",
           site%in%c("Furbish","Eldridge","Mile South","Drake's Island","Marshall Point","Scarborough Marsh","Scarborough Marsh Nonesuch River","Scarborough River")~"ME",
         )
  )%>%
  select(logger, lat,long, site, state)

shp_all_non_openwater<-shp_all_non_openwater%>%
  left_join(dplyr::select(read.csv(paste0(Dir,"Data/Environmental_Covariates/Elevation/3DEP_all_loggers_15mbuff.csv")),logger, site, elevation_navd88_15=mean),
            by=c("logger","site"))%>%
  left_join(dplyr::select(read.csv(paste0(Dir,"Data/Environmental_Covariates/Elevation/3DEP_all_loggers_5mbuff.csv")),logger, site, elevation_navd88_5=mean),
            by=c("logger","site"))


write.csv(st_drop_geometry(shp_all_non_openwater),paste0(Dir,"Derived Data/01_Cleaned_water_logger_data/all_logger_locations_OWremoved_attribs.csv"),row.names=F)
