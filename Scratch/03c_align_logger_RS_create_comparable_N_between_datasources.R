## 4. Create comparable datasets across satellites + NOAA data  --------------------
# do this two times, with PALSAR and without PALSAR since it has very limited data

# 4a) get observation count by depth/veg group for the most limited dataset being compared

# group depth into 5cm intervals
breaks<-seq(from=min(logger_sat_join2[["pal"]]$surf_depth), to=max(logger_sat_join2[["pal"]]$surf_depth), by =0.1)
if (max(logger_sat_join2[["pal"]]$surf_depth) > max(breaks)) {
  breaks <- c(breaks, max(logger_sat_join2[["pal"]]$surf_depth))
}

#get counts
palsar_count<-logger_sat_join2[["pal"]]%>%
  mutate(season=case_when(
    month%in%c(3:5)~"spring",
    month%in%c(6:8)~"summer",
    month%in%c(9:11)~"fall",
    month%in%c(12,1:2)~"winter"
  ),
  depth_10cm=cut(surf_depth, breaks=breaks, include.lowest=T,right=F))%>%
  group_by(site,season,depth_10cm)%>%
  count()%>%
  mutate(dat_type=paste(site,season,depth_10cm,sep="_"))%>%
  ungroup()%>%
  dplyr::select(dat_type,n)

hls_test<-logger_sat_join2[["hls"]]%>%
  filter(surf_depth>min(logger_sat_join2[["pal"]]$surf_depth)&surf_depth<max(logger_sat_join2[["pal"]]$surf_depth))%>%
  mutate(season=case_when(
    month%in%c(3:5)~"spring",
    month%in%c(6:8)~"summer",
    month%in%c(9:11)~"fall",
    month%in%c(12,1:2)~"winter"
  ),
  depth_10cm=cut(surf_depth, breaks=breaks, include.lowest=T,right=F),
  dat_type=paste(site,season,depth_10cm,sep="_"))%>%
  filter(dat_type%in%palsar_count$dat_type)%>%
  left_join(palsar_count,by="dat_type")%>%
  group_by(dat_type)%>%
  mutate(count=row_number())%>%
  filter(count<=n)%>%
  ungroup()


sent_test<-logger_sat_join2[["sent"]]%>%
  filter(surf_depth>min(logger_sat_join2[["pal"]]$surf_depth)&surf_depth<max(logger_sat_join2[["pal"]]$surf_depth))%>%
  mutate(season=case_when(
    month%in%c(3:5)~"spring",
    month%in%c(6:8)~"summer",
    month%in%c(9:11)~"fall",
    month%in%c(12,1:2)~"winter"
  ),
  depth_10cm=cut(surf_depth, breaks=breaks, include.lowest=T,right=F),
  dat_type=paste(site,season,depth_10cm,sep="_"))%>%
  filter(dat_type%in%palsar_count$dat_type)%>%
  left_join(palsar_count,by="dat_type")%>%
  group_by(dat_type)%>%
  mutate(count=row_number())%>%
  filter(count<=n)%>%
  ungroup()


noaa_test<-station_depths%>%
  filter(surf_depth>min(logger_sat_join2[["pal"]]$surf_depth)&surf_depth<max(logger_sat_join2[["pal"]]$surf_depth))%>%
  mutate(datetime=ifelse(nchar(datetime)<=10,paste0(datetime, "00:00:00"),datetime),
         datetime=ymd_hms(datetime))%>%
  mutate(month=month(datetime),
         season=case_when(
           month%in%c(3:5)~"spring",
           month%in%c(6:8)~"summer",
           month%in%c(9:11)~"fall",
           month%in%c(12,1:2)~"winter"
         ),
         depth_10cm=cut(surf_depth, breaks=breaks, include.lowest=T,right=F),
         dat_type=paste(site,season,depth_10cm,sep="_"))%>%
  filter(dat_type%in%palsar_count$dat_type)%>%
  left_join(palsar_count,by="dat_type")%>%
  group_by(dat_type)%>%
  mutate(count=row_number())%>%
  filter(count<=n)%>%
  ungroup()


keep_sat_compare<-Reduce(intersect,list(sent_test$dat_type,hls_test$dat_type,palsar_count$dat_type))
keep_noaa_compare<-Reduce(intersect,list(sent_test$dat_type,hls_test$dat_type,palsar_count$dat_type,noaa_test$dat_type))

hls_comparable<-hls_test%>%
  filter(dat_type%in%keep_sat_compare)%>%
  dplyr::select(-dat_type,-n,-count)
sent_comparable<-sent_test%>%
  filter(dat_type%in%keep_sat_compare)%>%
  dplyr::select(-dat_type,-n,-count)
pal_comparable<-logger_sat_join2[["pal"]]%>%
  mutate(season=case_when(
    month%in%c(3:5)~"spring",
    month%in%c(6:8)~"summer",
    month%in%c(9:11)~"fall",
    month%in%c(12,1:2)~"winter"
  ),
  depth_10cm=cut(surf_depth, breaks=breaks, include.lowest=T,right=F))%>%
  mutate(dat_type=paste(site,season,depth_10cm,sep="_"))%>%
  filter(dat_type%in%keep_sat_compare)%>%
  dplyr::select(-dat_type)
station_comparable<-noaa_test%>%
  filter(dat_type%in%keep_sat_compare)%>%
  dplyr::select(-dat_type,-n,-count)


hls_comparable_noaa<-hls_test%>%
  filter(dat_type%in%keep_noaa_compare)%>%
  dplyr::select(-dat_type,-n,-count)
sent_comparable_noaa<-sent_test%>%
  filter(dat_type%in%keep_noaa_compare)%>%
  dplyr::select(-dat_type,-n,-count)
pal_comparable_noaa<-logger_sat_join2[["pal"]]%>%
  mutate(season=case_when(
    month%in%c(3:5)~"spring",
    month%in%c(6:8)~"summer",
    month%in%c(9:11)~"fall",
    month%in%c(12,1:2)~"winter"
  ),
  depth_10cm=cut(surf_depth, breaks=breaks, include.lowest=T,right=F))%>%
  mutate(dat_type=paste(site,season,depth_10cm,sep="_"))%>%
  filter(dat_type%in%keep_noaa_compare)%>%
  dplyr::select(-dat_type)
station_comparable_noaa<-noaa_test%>%
  filter(dat_type%in%keep_sat_compare)%>%
  dplyr::select(-dat_type,-n,-count)


hls_comparable%>%group_by(flooded)%>%count()
sent_comparable%>%group_by(flooded)%>%count()
pal_comparable%>%group_by(flooded)%>%count()
station_comparable%>%group_by(flooded)%>%count()

hls_comparable_noaa%>%group_by(flooded)%>%count()
sent_comparable_noaa%>%group_by(flooded)%>%count()
pal_comparable_noaa%>%group_by(flooded)%>%count()
station_comparable_noaa%>%group_by(flooded)%>%count()

# 5. Make some summary tables of data availability ---------------------------
# combine the NOAA supplemented datasets across satellites
sum_list2<-list()
sum_list2[[1]]<-logger_sat_join2[["hls"]]%>%
  dplyr::select(datetime=datetime_rs,datetime_log,logger,site,flooded,depth_uncertainty,noaa,state)%>%
  mutate(satellite="HLS")
sum_list2[[2]]<-logger_sat_join2[["sent"]]%>%
  dplyr::select(datetime,logger,datetime_log,site,flooded,depth_uncertainty,noaa,state)%>%
  mutate(satellite="Sentinel-1")
sum_list2[[3]]<-logger_sat_join2[["pal"]]%>%
  dplyr::select(datetime,logger,datetime_log,site,flooded,depth_uncertainty,noaa,state)%>%
  mutate(satellite="PALSAR-2")

sat_dat_all2<-do.call('rbind',sum_list2)%>%
  mutate(month=month(datetime))


# combine the comparable datasets across satellites
sum_list3<-list()
sum_list3[[1]]<-hls_comparable_noaa%>%
  dplyr::select(datetime=datetime_rs,datetime_log,logger,site,flooded,depth_uncertainty,noaa,state)%>%
  mutate(satellite="HLS")
sum_list3[[2]]<-sent_comparable_noaa%>%
  dplyr::select(datetime,logger,datetime_log,site,flooded,depth_uncertainty,noaa,state)%>%
  mutate(satellite="Sentinel-1")
sum_list3[[3]]<-pal_comparable_noaa%>%
  dplyr::select(datetime,logger,datetime_log,site,flooded,depth_uncertainty,noaa,state)%>%
  mutate(satellite="PALSAR-2")

sat_dat_all3<-do.call('rbind',sum_list3)%>%
  mutate(month=month(datetime))


#tally number of images that were added in total and how many sites were supplemented
noaa_additions<-sat_dat_all2%>%
  filter(noaa==1)%>%
  group_by(satellite,site)%>%
  count()%>%
  ungroup()
noaa_additions%>%
  group_by(satellite)%>%
  summarise(n_sites=n(),
            n_obs=sum(n))


# tally number of images per site, state
obs_per_site_state<-sat_dat_all2%>%
  group_by(satellite,site,state)%>%
  count()

ggplot(obs_per_site_state,aes(x=n))+
  geom_histogram()+
  facet_wrap(~satellite,scales="free_x")+
  labs(x="Number of observations per marsh")+
  theme_bw(base_size=12)


obs_per_site_state_compare<-sat_dat_all3%>%
  group_by(satellite,site,state)%>%
  count()

ggplot(obs_per_site_state_compare,aes(x=n))+
  geom_histogram()+
  facet_wrap(~satellite,scales="free_x")+
  labs(x="Number of observations per marsh")+
  theme_bw(base_size=12)

# tally number of images, sites, states covered by each satellite
sat_dat_all2%>%
  group_by(satellite)%>%
  summarise(n_images=n(),
            n_loggers=length(unique(logger)),
            n_sites=length(unique(site)),
            n_states=length(unique(state)),
            states=toString(unique(state)),
            months=toString(unique(month))
  )

# tally monthly coverage by images
ggplot(sat_dat_all2, 
       aes(x=as.factor(month)))+
  geom_bar(aes(fill=satellite),position = "dodge")



sat_dat_all3%>%
  group_by(satellite)%>%
  summarise(n_images=n(),
            n_loggers=length(unique(logger)),
            n_sites=length(unique(site)),
            n_states=length(unique(state)),
            states=toString(unique(state)),
            months=toString(unique(month))
  )

# tally monthly coverage by images
ggplot(sat_dat_all3, 
       aes(x=as.factor(month)))+
  geom_bar(aes(fill=satellite),position = "dodge")





## 6. Write aligned satellite indicator/logger depths to file --------------------
# HLS indicators joined to logger measurements based on timestamps within 15 minutes of each other
write.csv(logger_sat_join2[["hls"]],paste0(Dir,"Derived Data/Aligned_logger_satellite_data/hls_logger_join.csv"), row.names=F)
# sentinel 1 indicators joined to logger measurements based on timestamps within 15 minutes of each other
write.csv(logger_sat_join2[["sent"]],paste0(Dir,"Derived Data/Aligned_logger_satellite_data/sent_logger_join.csv"), row.names=F)
# PALSAR indicators joined to logger measurements based on timestamps within 15 minutes of each other
write.csv(logger_sat_join2[["pal"]],paste0(Dir,"Derived Data/Aligned_logger_satellite_data/pal_logger_join.csv"), row.names=F)


# HLS indicators joined to logger measurements based on timestamps, filtered to include data shared across satellites+stations for direct comparison of accuracy
write.csv(hls_comparable_noaa,paste0(Dir,"Derived Data/Aligned_logger_satellite_data/hls_logger_join_comparable.csv"), row.names=F)
# sentinel 1 indicators joined to logger measurements based on timestamps, filtered to include data shared across satellites+stations for direct comparison of accuracy
write.csv(sent_comparable_noaa,paste0(Dir,"Derived Data/Aligned_logger_satellite_data/sent_logger_join_comparable.csv"), row.names=F)
# PALSAR indicators joined to logger measurements based on timestamps, filtered to include data shared across satellites+stations for direct comparison of accuracy
write.csv(pal_comparable_noaa,paste0(Dir,"Derived Data/Aligned_logger_satellite_data/pal_logger_join_comparable.csv"), row.names=F)
# Tide station depths joined to logger measurements based on timestamps, filtered to include data shared across satellites+stations for direct comparison of accuracy
write.csv(station_comparable_noaa,paste0(Dir,"Derived Data/station_flood_estimates/station_logger_join_comparable.csv"), row.names=F)




#-------------------------------------
#comparable by veg-depth groups
#get counts, group so that satellites have the most over lapping observations. 
# drop observations in categories that have no overlap. these are observations that are very different  from those found in other datasets
# subset categories so they have the same sample size across data sources (subset to the min across sources)
base_count<-sat_dat_notNOAA%>%
  group_by(satellite,site,season,year)%>%
  count()%>%
  ungroup()%>%
  mutate(group=paste(site,season,year,sep="_"))%>%
  arrange(group)


base_count1<-do.call('rbind',base_count)%>%
  group_by(depth_ndvi)%>%
  mutate(num_sats=n())%>%
  filter(num_sats>1)%>%
  summarise(base_n=min(n))%>%
  ungroup()
base_count2<-do.call('rbind',base_count)%>%
  group_by(depth_ndvi)%>%
  mutate(num_sats=n())%>%
  filter(num_sats>2)%>%
  summarise(base_n=min(n))%>%
  ungroup()

set.seed(123)
hls_test<-logger_sat_join2[["hls"]]%>%
  mutate(depth_10cm=round((surf_depth*100)/10)*10,
         ndvi_5=round(round(NDVI / 0.5) * 0.5, 1),
         depth_ndvi=paste(depth_10cm,ndvi_5,sep="_"))%>%
  filter(depth_ndvi%in%base_count1$depth_ndvi)%>%
  group_by(depth_ndvi)%>%
  mutate(count=n())
hls_test_list<-list()
for(i in 1:nrow(base_count1)){
  hls_test_list[[i]]<- hls_test%>%
    filter(depth_ndvi==base_count1[i,]$depth_ndvi)%>%
    slice_sample(n = base_count1[i,]$base_n)
}
hls_test1<-do.call('rbind',hls_test_list)

set.seed(123)
hls_test<-logger_sat_join2[["hls"]]%>%
  mutate(depth_10cm=round((surf_depth*100)/10)*10,
         ndvi_5=round(round(NDVI / 0.5) * 0.5, 1),
         depth_ndvi=paste(depth_10cm,ndvi_5,sep="_"))%>%
  filter(depth_ndvi%in%base_count2$depth_ndvi)%>%
  group_by(depth_ndvi)%>%
  mutate(count=n())
hls_test_list<-list()
for(i in 1:nrow(base_count2)){
  hls_test_list[[i]]<- hls_test%>%
    filter(depth_ndvi==base_count2[i,]$depth_ndvi)%>%
    slice_sample(n = base_count2[i,]$base_n)
}
hls_test2<-do.call('rbind',hls_test_list)


set.seed(123)
sent_test<-logger_sat_join2[["sent"]]%>%
  mutate(depth_10cm=round((surf_depth*100)/10)*10,
         ndvi_5=round(round(NDVI / 0.5) * 0.5, 1),
         depth_ndvi=paste(depth_10cm,ndvi_5,sep="_"))%>%
  filter(depth_ndvi%in%base_count$depth_ndvi)%>%
  group_by(depth_ndvi)%>%
  mutate(count=n())
sent_test_list<-list()
for(i in 1:nrow(base_count)){
  sent_test_list[[i]]<- sent_test%>%
    filter(depth_ndvi==base_count[i,]$depth_ndvi)%>%
    slice_sample(n = base_count[i,]$base_n)
}
sent_test2<-do.call('rbind',sent_test_list)



station_keep<-sent_test2%>%
  mutate(id=paste(logger,datetime,sep="_"))
station_test<-station_depths%>%
  mutate(id=paste(logger,datetime,sep="_"))%>%
  filter(id%in%station_keep$id)

