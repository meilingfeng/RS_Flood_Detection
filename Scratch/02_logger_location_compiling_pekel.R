# 1. Load supplemental open water data ---------------------------------
# Pekel et al permanent surface water rasters (how often a Landsat pixel was flooded between 1984-2024)
#pekel1<-rast(paste0(Dir,"Data/Pekel_water_raster/water_occurrence_80W_40N_v1_5_2024.tif"))#southern half of study region
#pekel2<-rast(paste0(Dir,"Data/Pekel_water_raster/water_occurrence_80W_50N_v1_5_2024.tif"))#northern half of study region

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



# 3. filter out loggers deployed on open water --------------------------------
# Avoid evaluating flood detection in pixels that are permanent water
# Determine whether to remove loggers based on: 
# 1) whether the logger is within 30m of pixels classified as flooded >=80% of the time between 1984-2024 (40 years)
#buffer the logger locations by 15m
logger_buff<-st_buffer(shp_all,15)
# get the weighted avg %time a pixel is flooded within a 30m buffer of logger locations (first for northern half of study area)
pekel1_ext<-exact_extract(pekel1, st_transform(logger_buff,crs(pekel1)), #set coord system of nest points to raster layer
                          function(df) summarize(group_by(df,value,logger),n=sum(coverage_fraction),.groups='drop'),
                          summarize_df=T,include_cols='logger')
# convert cell coverage to weighted average by multiplying count by value and summing the weighted values in each buffer(logger)
pekel1_ext2<-group_by(pekel1_ext,logger)%>%
  # remove locations within raster layer extent but not in marsh area.
  filter(!(is.nan(value)|is.na(value)))%>%
  mutate(n=n/sum(n,na.rm=T),
         weighted=n*value)%>%
  summarise(water_occur_avg=round(sum(weighted,na.rm=T),digits=2))%>%
  ungroup()

# get the weighted avg %time a pixel is flooded within a 30m buffer of logger locations (then for southern half of study area)
pekel2_ext<-exact_extract(pekel2, st_transform(logger_buff,crs(pekel2)), #set coord system of nest points to raster layer
                          function(df) summarize(group_by(df,value,logger),n=sum(coverage_fraction),.groups='drop'),
                          summarize_df=T,include_cols='logger')
# convert cell coverage to weighted average by multiplying count by value and summing the weighted values in each buffer(logger)
pekel2_ext2<-group_by(pekel2_ext,logger)%>%
  # remove locations within raster layer extent but not in marsh area.
  filter(!(is.nan(value)|is.na(value)))%>%
  mutate(n=n/sum(n,na.rm=T),
         weighted=n*value)%>%
  summarise(water_occur_avg=round(sum(weighted,na.rm=T),digits=2))%>%
  ungroup()

# then combine the two halfs of the study area
pekel_ext<-rbind(pekel1_ext2,pekel2_ext2)%>%
  # and filter for loggers that spent >70% of the time over the last 40 years as permanent water
  filter(water_occur_avg>=70)
# flag as T if permanent water
shp_all$pekel<-shp_all$logger%in%pekel_ext$logger



# filter out NWI==F and nwi_frac==F (not overlapping marsh and less than 50% marsh within 30m) OR flooded >=70% of time
# After plotting, Quon_SP_-27, MP_2024_8083, FURB_2024_1670, MS_2022_1673, MS_2024_1673, MS_2022_1677, MS_20232_1801,
# MS_2023_1674, MS_2023_1670, MS_2023_4831, MS_2023_1672 should NOT be dropped
# Thor_10960735, 20697945-Cascade-Salt101224, "ELDR_2023_8080","ELDR_2023_1677","MS_2022_1670","20697943-USBlackptRd" should be dropped

shp_all_non_openwater<-shp_all%>%
  filter(!((nwi==F&nwi_frac==F)|pekel==T|logger%in%c("Thor_10960735", "20697945-Cascade-Salt101224",
                                                     "ELDR_2023_8080","ELDR_2023_1677","MS_2022_1670","20697943-USBlackptRd")) |
           logger%in%c("Quon_SP_-27", "MP_2024_8083", "FURB_2024_1670", "MS_2022_1673", 
                       "MS_2024_1673","ELDR_2023_1670", "ELDR_2023_4831"))
# removes 37 loggers in or near open water, leaves 172 for analysis
dropped<-shp_all[!shp_all$logger%in%shp_all_non_openwater$logger,]

