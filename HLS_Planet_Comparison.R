library(sf)
library(tidyverse)
library(terra)
library(lubridate) #for handling dates and times

## Select case study sites with a high density of loggers to evaluate flood indicator methods
#-----------------------------------------------------------------------------------
#Set data directory to the location of the Water_Loggers folder
ch2Dir<-"D:/Dissertation/02_ch_flood_risk_detection/Data/Inputs/"
ch1Dir<-"D:/Dissertation/01_ch_nest_modeling/Data/Inputs/"

#load data
marshes<-st_read(paste0(ch1Dir,"SHARP_patches_bird_density.shp"))
log1<-st_read(paste0(ch2Dir,"Water_Loggers/DE_NJ/locations/DE_NJ_2023_2025_KRipple_loggerpts.shp"))
log2<-st_read(paste0(ch2Dir,"Water_Loggers/ME/locations/Scarb_2023_2024_BBennett_loggerpts.shp"))
log<-rbind(log1,log2)

# ensure the marshes are in the same coordinate system as the logger points
st_crs(log)==st_crs(marshes)
marshes<-st_transform(marshes,st_crs(log))

# Select marshes within 500 meters of any logger point
# Disable s2 geometry engine temporarily
sf_use_s2(FALSE)
# Repair invalid geometries
marshes <- st_make_valid(marshes)

study_marsh<-st_is_within_distance(marshes, log, dist = 500)
study_marsh_flag<-lengths(study_marsh)>0
marsh_select <- marshes[study_marsh_flag, ]

# Buffer the selected polygons by 500 meters
marsh_buff <- st_buffer(st_transform(marsh_select,crs=32618), dist = 500)%>%
  st_transform(crs=st_crs(log))

#create a convex hull around the marsh complexes to make the geometries easier to extract RS data at
convex<-st_convex_hull(marsh_buff)


# Plot polygons and points
bbox <- st_bbox(log2)  # zoom to Scarborough marsh

ggplot() +
  geom_sf(data = marshes, fill = "lightblue", color = "black") +
  geom_sf(data = log, color = "red", size = 2) +
  theme_minimal() +
  labs(title = "Polygons and Points", subtitle = "Red loggers overlaid on blue marshes")+
  coord_sf(xlim = c(bbox["xmin"], bbox["xmax"]),
           ylim = c(bbox["ymin"], bbox["ymax"]))



st_write(marsh_buff, paste0(ch2Dir,"boundaries/test_marshes.shp"),append=FALSE)
st_write(convex, paste0(ch2Dir,"boundaries/test_marshes_convex.shp"),append=FALSE)
