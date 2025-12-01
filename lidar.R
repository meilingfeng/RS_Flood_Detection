library(tidyverse)
library(terra)
library(sf)

inDir<-"D:/Flood_Index/Data/"



#Load nests and background points
species<- c("SALS","SESP","CLRA","WILL")
pts<-list()
for(i in 1:length(species)){
  pts[[i]]<-st_read(paste0("D:/Nest_Models/Outputs/Intermediate_outputs/Nest_locations/",species[i],"_nest_pres_bg_points.shp"))%>%
    dplyr::select(id)%>%
    mutate(species=species[i])
}

pts_all<-do.call('rbind',pts)

#Load 1 DEM at a time, extract at nests
zone<-c("NH_ME_Coast","MA_Coast","RI_Coast","LI_sound","NYC_Coast","NJ_Coast","MD_Coast")
list.files(path=outDir, pattern = paste0("lidar/US_3DEP/",zone,"/^",states[s],"_nests_all_HLS_bands_row"),full.names = T)