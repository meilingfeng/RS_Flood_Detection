
library(tidyverse)
library(sf)
library(mapview)
# execute this command only the first time you use ggpubfigs
#devtools::install_github("JLSteenwyk/ggpubfigs")
# load ggpubfigs
library(ggpubfigs)

library(terra)
library(tidyterra)
library(ggnewscale)

Dir<-"D:/Dissertation/02_ch_flood_risk_detection/"




# read in logger locations and stations
log_loc<-st_read(paste0(Dir,"Derived Data/01_Cleaned_water_logger_data/all_log_locs_ow_removed_withstations.shp"))
stations_loc<-st_read(paste0(Dir,"Derived Data/03_station_flood_estimates/NE_station_locations.shp"))
log_locs_station_pair<-read.csv(paste0(Dir,"Derived Data/01_Cleaned_water_logger_data/log_station_pairs.csv"))

# joined satellite-logger observations
logger_sat_join<-map(unlist(map(paste0(Dir,"Derived Data/05_Aligned_logger_satellite_data/"),~list.files(.,pattern = ".csv$",full.names=T))),
         function(x){
           read.csv(x)%>%
             mutate(datetime=ifelse(nchar(datetime)<=10,paste0(datetime, "00:00:00"),datetime),
                    datetime=ymd_hms(datetime))
         })
names(logger_sat_join)<-c("hls","pal","sent")



# read in contextual shapefiles for mapping
# states
states<-st_read(paste0(Dir,"Data/Geographic Boundaries/cb_2018_us_state_500k.shp"))%>%
  filter(NAME%in%c("Connecticut","Maine","New Hampshire","Massachusetts","Rhode Island","New York","Delaware","New Jersey","Vermont","Pennsylvania"))%>%
  st_transform(st_crs(log_loc))



mapview::mapview(log_loc,col.regions="blue")

# mapping info needed
# which sources are available for each logger? (use filtered_dat)
logger_sources<-do.call('rbind',map2(logger_sat_join,c("hls","pal","sent"),function(x,y){
  x%>%
    dplyr::select(logger)%>%
    mutate(source=y)
})
)%>%
  distinct()%>%
  group_by(logger)%>%
  summarise(sources=toString(sort(unique(source))))%>%
  mutate(sources=factor(case_when(
    sources=="hls, pal, sent"~"Optical, C-band SAR, and L-band SAR",
    sources=="hls, sent"~"Optical and C-band SAR",
    sources=="sent"~"C-band SAR"
  ),
  levels=c("Optical, C-band SAR, and L-band SAR","Optical and C-band SAR","C-band SAR"))
  )


# which loggers are included in the aligned datasets?
log_locs_filtered<-log_loc%>%
  filter(logger%in%logger_sources$logger)%>% # this removes ground loggers
  #add sources per logger
  left_join(logger_sources,by="logger")
log_locs_station_pair_filtered<-log_locs_station_pair%>%
  filter(logger%in%logger_sources$logger)

# select 1 image per source that aligns with 1 logger as an example 
# pick one of the sites in LI, lots of loggers clustered there and have all 3 satellites available
example_images<-do.call('rbind',map2(logger_sat_join,c("HLS","PAL","SENT"),function(x,y){
  
  x%>%
    dplyr::select(logger, datetime_rs)%>%
    mutate(source=y,
           year=year(datetime_rs),
           month=month(datetime_rs))%>%
      filter(logger=="Cuba",
             year==2023,#manually checked which dates were available for all satellites
             month==10)
})
)



sent_ex<-rast(paste0(Dir,"Data/Example images/SENT_VH.tif"))
pal_ex<-rast(paste0(Dir,"Data/Example images/PAL_HH.tif"))
hls_ex<-rast(paste0(Dir,"Data/Example images/HLS_RGB.tif"))

pal_fp <- st_as_sf(as.polygons(ext(pal_ex), crs = crs(pal_ex)))%>%
  mutate(source="PALSAR-2")
sent_fp <- st_as_sf(as.polygons(ext(sent_ex), crs = crs(sent_ex)))%>%
  mutate(source="Sentinel-1")
hls_fp <- st_as_sf(as.polygons(ext(hls_ex), crs = crs(hls_ex)))%>%
  mutate(source="HLS")
fp<-do.call('rbind',list(pal_fp,sent_fp,hls_fp))




inset_pts<-log_locs_filtered[log_locs_filtered$logger%in%c("East Meadow","North Green Sedge",
                                                           "OMNSA","High Meadow", "Lido","Cuba"),]

bb <- st_bbox(inset_pts)

expand <- 0.1

bb_expanded <- bb
bb_expanded["xmin"] <- bb["xmin"] - expand
bb_expanded["xmax"] <- bb["xmax"] + expand
bb_expanded["ymin"] <- bb["ymin"] - expand
bb_expanded["ymax"] <- bb["ymax"] + expand

bbox_poly <- st_as_sfc(bb_expanded)




# map
#first map just locations
main_p_plain<-
  ggplot()+
  geom_sf(data=states,fill="gray90",color="gray65")+
  #geom_sf(data = fp,
  #        aes(fill = "Satellite image footprint"),
  #        color = NA,
  #        alpha=0.2)+
  #  scale_fill_manual(values=c("Satellite image footprint"="blue"), name=NULL)+
  #  new_scale_fill()+
  geom_sf(data=log_locs_filtered,aes(shape="Water level logger"),fill="black",color="white",size=3)+
  geom_sf(data=stations_loc[stations_loc$id%in%log_locs_station_pair_filtered$station,],aes(shape="Tide monitoring station"), color="white",fill="red",size=3)+
  geom_sf(
    data = bbox_poly,
    fill = NA,
    color = "black",
    linewidth = 1
  )+
  coord_sf(crs=st_crs(stations_loc), xlim = st_bbox(stations_loc)[c(1,3)]+0.2, ylim = st_bbox(stations_loc)[c(2,4)]-0.2)+
  theme_void()+
  theme(
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 14),
    legend.justification=c(0,1),
    legend.position = c(0.6, 0.25),
    legend.background = element_rect(fill = "white", color = NA),
    legend.key = element_rect(fill = "white")
  )+
  scale_fill_manual(values = c(friendly_pal("ito_seven")[1:5],"darkgrey"),name="Satellite data availability at loggers")+
  scale_shape_manual(
    name = NULL,
    values = c(
      "Tide monitoring station" = 24,
      "Water level logger" = 21
    )
  ) +
  guides(
    shape = guide_legend(order = 1,override.aes = list(size = c(3,3),fill = c("red","black"),color = c( "white","white"))),
    fill = guide_legend(order = 2,override.aes = list(size = 3, shape= 21, color="white"))
  )+
  theme(
    legend.text=element_text(size=18)
  )

main_p_plain
ggsave(paste0(Dir,"Figures/logger_station_locations_map.jpeg"),width = 8,height = 10,dpi = "retina") 



#then map just logger locations with satellite data
main_p<-
  ggplot()+
  geom_sf(data=states,fill="gray90",color="gray65")+
  #geom_sf(data = fp,
  #        aes(fill = "Satellite image footprint"),
  #        color = NA,
  #        alpha=0.2)+
  #  scale_fill_manual(values=c("Satellite image footprint"="blue"), name=NULL)+
  #  new_scale_fill()+
  geom_sf(data=log_locs_filtered,aes(fill=sources),shape=21,color="white",size=3)+
  #geom_sf(data=stations_loc[stations_loc$id%in%log_locs_station_pair_filtered$station,],aes(shape="Tide monitoring station"), color="white",fill="black",size=3)+
  #  geom_sf(
  #    data = bbox_poly,
  #    fill = NA,
  #    color = "black",
  #    linewidth = 1
  #  )+
  coord_sf(crs=st_crs(stations_loc), xlim = st_bbox(stations_loc)[c(1,3)]+0.2, ylim = st_bbox(stations_loc)[c(2,4)]-0.2)+
  theme_void()+
  theme(
        legend.text = element_text(size = 12),
        legend.title = element_text(size = 14),
        legend.justification=c(0,1),
        legend.position = c(0.6, 0.25),
        legend.background = element_rect(fill = "white", color = NA),
        legend.key = element_rect(fill = "white")
  )+
    scale_fill_viridis_d(name="Satellite data availability at loggers",end = 0.8,direction = 1)
main_p
ggsave(paste0(Dir,"Figures/logger_stations_sat_availability_map.jpeg"),width = 8,height = 10,dpi = "retina") 




#then map just logger locations with satellite data and inset
main_p<-
  ggplot()+
  geom_sf(data=states,fill="gray90",color="gray65")+
  #geom_sf(data = fp,
  #        aes(fill = "Satellite image footprint"),
  #        color = NA,
  #        alpha=0.2)+
  #  scale_fill_manual(values=c("Satellite image footprint"="blue"), name=NULL)+
  #  new_scale_fill()+
  geom_sf(data=log_locs_filtered,aes(fill=sources,shape="Water level logger"),color="white",size=3)+
  geom_sf(data=stations_loc[stations_loc$id%in%log_locs_station_pair_filtered$station,],aes(shape="Tide monitoring station"), color="white",fill="black",size=3)+
  geom_sf(
    data = bbox_poly,
    fill = NA,
    color = "black",
    linewidth = 1
  )+
  coord_sf(crs=st_crs(stations_loc), xlim = st_bbox(stations_loc)[c(1,3)]+0.2, ylim = st_bbox(stations_loc)[c(2,4)]-0.2)+
  theme_void()+
  theme(
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 14),
    legend.justification=c(0,1),
    legend.position = c(0.6, 0.25),
    legend.background = element_rect(fill = "white", color = NA),
    legend.key = element_rect(fill = "white")
  )+
  scale_fill_manual(values = c(friendly_pal("ito_seven")[1:5],"darkgrey"),name="Satellite data availability at loggers")+
  scale_shape_manual(
    name = NULL,
    values = c(
      "Tide monitoring station" = 24,
      "Water level logger" = 21
    )
  ) +
  guides(
    shape = guide_legend(order = 1,override.aes = list(size = c(3,3),fill = c("black", "black"),color = c("white", "white"))),
    fill = guide_legend(order = 2,override.aes = list(size = 3, shape= 21, color="white"))
  )




p_hls <- ggplot() +
  geom_spatraster_rgb(
    data = hls_ex,
    r = 3,
    g = 2,
    b = 1,
    stretch = "lin"
  ) +
  geom_sf(data=inset_pts,aes(fill=sources),color="white",size=3,shape=21)+
  scale_fill_manual(values = friendly_pal("ito_seven"))+
  theme_void()+
  theme(legend.position="none")+
  coord_sf(crs=st_crs(inset_pts), xlim = c(st_bbox(inset_pts)[1]-0.01,st_bbox(inset_pts)[3]+0.01), 
           ylim = c(st_bbox(inset_pts)[2]-0.02,st_bbox(inset_pts)[4]+0.01))+
  labs(title="HLS optical image (RGB)")

p_sent <- ggplot() +
  geom_spatraster(
    data = sent_ex,
    aes(fill=VH)) +
  scale_fill_distiller(palette = "Greys")+
  new_scale_fill()+
  geom_sf(data=inset_pts,aes(fill=sources),color="white",size=3,shape=21)+
  scale_fill_manual(values = friendly_pal("ito_seven"))+
  theme_void()+
  theme(legend.position="none")+
  coord_sf(crs=st_crs(inset_pts), xlim = c(st_bbox(inset_pts)[1]-0.01,st_bbox(inset_pts)[3]+0.01), 
           ylim = c(st_bbox(inset_pts)[2]-0.02,st_bbox(inset_pts)[4]+0.01))+
  labs(title="Sentinel-1 C-band SAR image (VH)")#8/27/24

p_pal <- ggplot() +
  geom_spatraster(
    data = pal_ex,
    aes(fill=HH))+
  scale_fill_distiller(palette = "Greys")+
  new_scale_fill()+
  geom_sf(data=inset_pts,aes(fill=sources),color="white",size=3,shape=21)+
  scale_fill_manual(values = friendly_pal("ito_seven"))+
  theme_void()+
  theme(legend.position="none")+
  coord_sf(crs=st_crs(inset_pts), xlim = c(st_bbox(inset_pts)[1]-0.01,st_bbox(inset_pts)[3]+0.01), 
           ylim = c(st_bbox(inset_pts)[2]-0.02,st_bbox(inset_pts)[4]+0.01))+
  labs(title="PALSAR-2 L-Band SAR image (HH)")


# Add inset images
library(jpeg)
station_img <- readJPEG(paste0(Dir,"Figures/NewLondon_NOAA_station.jpg"), native = TRUE)
log_img<-readJPEG(paste0(Dir,"Figures/Hobo_logger_IDLW_Saitz.jpg"), native = TRUE)
opt_img<-readJPEG(paste0(Dir,"Figures/RGB_LI_sample.jpg"), native = TRUE)
cband_img<-readJPEG(paste0(Dir,"Figures/Cband_LI_sample.jpg"), native = TRUE)
lband_img<-readJPEG(paste0(Dir,"Figures/Lband_LI_sample.jpg"), native = TRUE)
library(grid)

station_img_grob <- grobTree(
  rasterGrob(station_img),
  rectGrob(
    gp = gpar(
      fill = NA,
      col = "black",
      lwd = 2
    )
  )
)

log_img_grob <- grobTree(
  rasterGrob(log_img),
  rectGrob(
    gp = gpar(
      fill = NA,
      col = "black",
      lwd = 2
    )
  )
)

p_opt <- wrap_elements(panel = rasterGrob(opt_img, interpolate = TRUE))+
  ggtitle("HLS optical image (True color)")+
  theme(plot.title = element_text(hjust = 0.5, size = 18))
p_cband <- wrap_elements(panel = rasterGrob(cband_img, interpolate = TRUE))+
  ggtitle("Sentinel-1 C-band SAR image (VH backscatter)")+
  theme(plot.title = element_text(hjust = 0.5, size = 18))
p_lband<- wrap_elements(panel = rasterGrob(lband_img, interpolate = TRUE))+
  ggtitle("PALSAR-2 L-Band SAR image (HH backscatter)")+
  theme(plot.title = element_text(hjust = 0.5, size = 18))

# Stack images vertically
sample_images <- p_opt /
  plot_spacer() /
  p_cband /
  plot_spacer() /
  p_lband +
  plot_layout(heights = c(1, 0.1, 1, 0.1, 1))


main_p2<-main_p_plain +
  inset_element(
    p=station_img_grob,
    left = 0.38,
    bottom = 0.68,
    right = 0.62,
    top = 0.93,
    ignore_tag=T
  )+

  inset_element(
    p=log_img_grob,
    left = 0.11,
    bottom = 0.56,
    right = 0.32,
    top = 0.8,
    ignore_tag = T
  )


(main_p2+(sample_images))+plot_annotation(tag_levels = "A")&
  theme(plot.tag=element_text(size=18,face="bold"))
ggsave(paste0(Dir,"Figures/logger_stations_map_with_inset.jpeg"),width = 15,height = 10,dpi = "retina")  


