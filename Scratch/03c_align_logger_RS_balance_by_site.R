
## 3. Add extended time series from NOAA data ---------------------------
# PALSAR has very few flooded images to train the BRT. Can we add images from NOAA to increase the number of flooded training pixels?
# ideally want to add images that balance representation among the different marshes so the models can predict across different site features.

# count image availability without noaa extensions
logger_sat_join_notNOAA<-lapply(logger_sat_join,function(x){
  x%>%filter(noaa==0)
})
lapply(logger_sat_join_notNOAA,function(x){x%>%group_by(flooded)%>%count()})

# merge data across satellites to summarise
sum_list<-list()
sum_list[[1]]<-logger_sat_join[["hls"]]%>%
  dplyr::select(datetime=datetime_rs,datetime_log,logger,site,flooded,depth_uncertainty,noaa,state)%>%
  mutate(satellite="HLS")%>%
  #give each row a unique ID to aid in filtering later on
  mutate(id=paste0(satellite,row_number()))
sum_list[[2]]<-logger_sat_join[["sent"]]%>%
  dplyr::select(datetime,logger,datetime_log,site,flooded,depth_uncertainty,noaa,state)%>%
  mutate(satellite="Sentinel-1")%>%
  #give each row a unique ID to aid in filtering later on
  mutate(id=paste0(satellite,row_number()))
sum_list[[3]]<-logger_sat_join[["pal"]]%>%
  dplyr::select(datetime,logger,datetime_log,site,flooded,depth_uncertainty,noaa,state)%>%
  mutate(satellite="PALSAR-2")%>%
  #give each row a unique ID to aid in filtering later on
  mutate(id=paste0(satellite,row_number()))


sat_dat_all<-do.call('rbind',sum_list)%>%
  mutate(month=month(datetime))


# tally number of images per site per satellite
ggplot(sat_dat_all%>%filter(satellite=="PALSAR-2"), #&noaa==0
       aes(x=site))+
  geom_bar(aes(fill=as.factor(noaa)),position = "stack")

# get the max number of images per site for each satellite (we want to add images to loggers that are below this number)
row_lims<-sat_dat_all%>%
  group_by(satellite,site,noaa)%>%
  count()%>%
  pivot_wider(names_from = noaa,values_from = n)%>%
  ungroup()%>%
  group_by(satellite)%>%
  mutate(max_img=max(`0`,na.rm=T),# 0 indicates max images matched to logger, not station, data
         #the number of images that could be added to increase the image count per site to the max across sites
         imag_to_add=case_when(
           #if the site has less than the max # images across loggers, add NOAA images up to the max
           (max_img-`0`>0)&!is.na(`0`)~max_img-`0`,
           #if the site has the max, dont add anymore
           (max_img-`0`==0)&!is.na(`0`)~0,
           #if the sites doesnt have images without NOAA, add up to the max
           is.na(`0`)&!is.na(`1`)~max_img))%>%
  dplyr::select(site, satellite,imag_to_add)%>%
  ungroup()

#start by adding flooded images
flooded_to_add<-sat_dat_all%>%
  filter(noaa==1,flooded==1)%>%
  arrange(satellite,site,desc(datetime))%>% #arranging by descending date time should prioritize dates closest to the logger deployment (post 2020 for most) and should arrange so each logger per site is added to equally
  group_by(satellite,site)%>%
  mutate(count=row_number())%>%
  left_join(row_lims,by=c("satellite","site"))%>%
  filter(count<=imag_to_add)%>%
  ungroup()

#add any remaining images from the dry images
dry_row_lims<-flooded_to_add%>%
  group_by(satellite,site)%>%
  summarise(n_added=n(),
            imag_to_add=max(imag_to_add))%>%
  mutate(imag_to_add=imag_to_add-n_added,
         sat_site=paste0(satellite,site))%>%#create a unique id based on site-satellite pair to join to the old row limits dataframe
  dplyr::select(site,satellite,imag_to_add,sat_site)

dry_row_lims<-row_lims%>%
  mutate(sat_site=paste0(satellite,site))%>%
  filter(!sat_site%in%dry_row_lims$sat_site)%>%
  rbind(dry_row_lims)%>%
  dplyr::select(-sat_site)

dry_to_add<-sat_dat_all%>%
  filter(noaa==1,flooded==0)%>%
  arrange(satellite,site,desc(datetime))%>%
  group_by(satellite,site)%>%
  mutate(count=row_number())%>%
  left_join(dry_row_lims,by=c("satellite","site"))%>%
  filter(count<=imag_to_add)%>%
  ungroup()

#select only the added NOAA images in the aligned logger-satellite datasets
to_add<-rbind(dry_to_add,flooded_to_add)

logger_sat_join2<-mapply(function(x,y){
  x%>%
    mutate(satellite=y,
           id=paste0(satellite,row_number()))%>%
    filter(id%in%to_add$id|noaa==0)%>%
    dplyr::select(-id,-satellite)
},
logger_sat_join,c("HLS","PALSAR-2","Sentinel-1"))


# get count of flooded, dry images. only adds 4 flooded images to PALSAR...
lapply(logger_sat_join2,function(x){x%>%group_by(flooded)%>%count()})

#check plots again to see if the images are more evenly distributed across loggers
# tally number of images per site per satellite
ggplot(logger_sat_join2[["pal"]], 
       aes(x=site))+
  geom_bar(aes(fill=as.factor(noaa)),position = "stack")

ggplot(logger_sat_join2[["pal"]]%>%group_by(site)%>%
         #filter(noaa==0)%>%
         count(), 
       aes(x=n))+
  geom_histogram()



#--------------------------
#balance by depth-veg group
## 3. Balance samples across depths and veg types ---------------------------
# PALSAR has very few flooded images to train the BRT. Can we add images from NOAA to increase the number of flooded training pixels?
# ideally want to add images that balance representation among the different marshes so the models can predict across different site features.

# count image availability without noaa extensions
logger_sat_join_notNOAA<-lapply(logger_sat_join,function(x){
  x%>%filter(noaa==0)
})
lapply(logger_sat_join_notNOAA,function(x){x%>%group_by(flooded)%>%count()})

# merge data across satellites to summarise
sum_list<-list()
sum_list[[1]]<-logger_sat_join[["hls"]]%>%
  dplyr::select(datetime=datetime_rs,datetime_log,logger,site,flooded,surf_depth,depth_uncertainty,noaa,state)%>%
  mutate(satellite="HLS")%>%
  #give each row a unique ID to aid in filtering later on
  mutate(id=paste0(satellite,row_number()),
         year=year(datetime),
         month=month(datetime),
         surf_depth_cap=ifelse(surf_depth<0,0,surf_depth))%>%
  left_join(ndvi,by=c("logger","year","month"))%>%
  dplyr::filter(!is.na(NDVI))%>%
  mutate(NDVI=round(NDVI,1))
sum_list[[2]]<-logger_sat_join[["sent"]]%>%
  dplyr::select(datetime,logger,datetime_log,site,flooded,surf_depth,depth_uncertainty,noaa,state)%>%
  mutate(satellite="Sentinel-1")%>%
  #give each row a unique ID to aid in filtering later on
  mutate(id=paste0(satellite,row_number()),
         year=year(datetime),
         month=month(datetime),
         surf_depth_cap=ifelse(surf_depth<0,0,surf_depth))%>%
  left_join(ndvi,by=c("logger","year","month"))%>%
  dplyr::filter(!is.na(NDVI))%>%
  mutate(NDVI=round(NDVI,1))
sum_list[[3]]<-logger_sat_join[["pal"]]%>%
  dplyr::select(datetime,logger,datetime_log,site,flooded,surf_depth,depth_uncertainty,noaa,state)%>%
  mutate(satellite="PALSAR-2")%>%
  #give each row a unique ID to aid in filtering later on
  mutate(id=paste0(satellite,row_number()),
         year=year(datetime),
         month=month(datetime),
         surf_depth_cap=ifelse(surf_depth<0,0,surf_depth))%>%
  left_join(ndvi,by=c("logger","year","month"))%>%
  dplyr::filter(!is.na(NDVI))%>%
  mutate(NDVI=round(NDVI,1))


sat_dat_all<-do.call('rbind',sum_list)


## fix station data to have datetime of loggers
## compare depths from 0-max since dont focus on predicting below ground levels

# get the max number of images per site for each satellite (we want to add images to loggers that are below this number)
row_lims<-sat_dat_all%>%
  group_by(satellite,surf_depth_cap,NDVI,noaa)%>%
  count()%>%
  pivot_wider(names_from = noaa,values_from = n)%>%
  ungroup()%>%
  group_by(satellite)%>%
  mutate(max_img=max(`0`,na.rm=T),# 0 indicates max images matched to logger, not station, data
         #the number of images that could be added to increase the image count per site to the max across sites
         imag_to_add=case_when(
           #if the site has less than the max # images across loggers, add NOAA images up to the max
           (max_img-`0`>0)&!is.na(`0`)~max_img-`0`,
           #if the site has the max, dont add anymore
           (max_img-`0`==0)&!is.na(`0`)~0,
           #if the sites doesnt have images without NOAA, add up to the max
           is.na(`0`)&!is.na(`1`)~max_img))%>%
  dplyr::select(surf_depth_cap,NDVI, satellite,imag_to_add)%>%
  ungroup()

#start by adding images from NOAA extrapolations
to_add<-sat_dat_all%>%
  filter(noaa==1)%>%
  arrange(satellite,surf_depth,NDVI,desc(datetime), site)%>% #arranging by descending date time should prioritize dates closest to the logger deployment (post 2020 for most) and should arrange so each logger per site is added to equally
  group_by(satellite,surf_depth,NDVI)%>%
  mutate(count=row_number())%>%
  left_join(row_lims,by=c("satellite","surf_depth","NDVI"))%>%
  filter(count<=imag_to_add)%>%
  ungroup()



# now thin images from groups with a lot of data -
# remove data until all groups are capped at the mean or 10 images, whichever is higher
remove_list<-lapply(sum_list,Balance.Max.Depth)
remove<-do.call("rbind",remove_list)

logger_sat_join2<-mapply(function(x,y){
  x%>%
    mutate(satellite=y,
           id=paste0(satellite,row_number()))%>%
    filter(id%in%to_add$id|noaa==0)%>%
    filter(!(id%in%remove$id))%>%
    dplyr::select(-id,-satellite)
},
logger_sat_join,c("HLS","PALSAR-2","Sentinel-1"))


# get count of flooded, dry images 
#before and after
lapply(logger_sat_join_notNOAA,function(x){x%>%group_by(flooded)%>%count()})
lapply(logger_sat_join2,function(x){x%>%group_by(flooded)%>%count()})

nrow(sat_dat_all%>%filter(satellite=="HLS"&noaa==1))#total possible noaa images to add
nrow(to_add%>%filter(satellite=="HLS"))#total added that increased groups to max

#check plots to see if the images are more evenly distributed across depth/veg groups
logger_sat_join2<-lapply(logger_sat_join2,function(x){x%>%
    mutate(year=year(datetime),
           month=month(datetime),
           depth_5cm=cut(surf_depth, 
                         breaks=brks, 
                         include.lowest=T,right=F,
                         labels=as.factor(brks[-1])),
           depth_5cm=ifelse(is.na(depth_5cm),0,depth_5cm))%>%
    dplyr::select(-contains("NDVI"))%>%
    left_join(ndvi,by=c("logger","year","month"))%>%
    dplyr::filter(!is.na(NDVI))%>%
    mutate(NDVI=round(NDVI,1))})

# before
ggplot(sat_dat_all%>%filter(satellite=="HLS"),aes(x=NDVI,y=surf_depth))+
  geom_count()+
  scale_size_area()+
  facet_wrap(~noaa)

# after
ggplot(logger_sat_join2[["hls"]],aes(x=NDVI,y=surf_depth))+
  geom_count()+
  scale_size_area()+
  facet_wrap(~noaa)

