# d. If any intervals are less than 15 min, standardize at this coarsest resolution. for data collected at 15 min intervals, shift so they are at 00, 15,30, 45 intervals
#if(min(dat6$step)<15){
#dat7<-dat6%>%
#  group_by(site, logger, monitoring_period)%>%
#  mutate(bin = floor_date(datetime, "15 minutes")) %>%
#  ungroup()%>%
#  group_by(site,logger, monitoring_period, bin) %>%
#  summarise(unit=first(unit),
#            depth=round(mean(depth,na.rm=T),3),
#            .groups = "drop")%>%
#  rename(datetime=bin)%>%
#  ungroup()
#}else{
#  dat7<-dat6%>%
#    dplyr::select(-step,-int_length)
#}


# e. Clip dataset to only include full months of observations (does the month have the expected number of obs based on 15 min sampling interval?)
#int <- dminutes(15)

#dat8 <- dat7 %>%
#  mutate(month_start = ymd_hms(paste(floor_date(datetime, "month"),"00:00:00")),
#         month_end = ymd_hms(paste(ceiling_date(datetime, "month",change_on_boundary=T),"23:59:00")),
#         month_period=lubridate::interval(month_start,month_end))%>%
#  group_by(site, logger, month_period) %>%
#  filter(
#    n() >= as.numeric((first(month_period)/ int)-960) #was most of the month sampled? give or take 10 days? 96 15-min intervals in 1 day * 10 = 960
#  ) %>%
#  ungroup()%>%
#  dplyr::select(-month_start,-month_end,-month_period)
formatted_dat_list[[i]]<-dat6
}

form_dat<-do.call('rbind',formatted_dat_list)


#### d) Format water-location join variables -------------
form_dat2<-form_dat%>%
  # create time intervals to join with RS data
  mutate(doy=yday(datetime),
         month=month(datetime))#%>%#create time intervals for each logger record
#group_by(site,logger,monitoring_period)%>%
#arrange(datetime)%>%
#mutate(interval=lubridate::interval(lag(datetime),datetime))%>%
#ungroup()
# for first obs in the TS (NA intervals), make the interval 15 min before the time step
#form_dat2[is.na(form_dat2$interval),]$interval<-lubridate::interval(form_dat2[is.na(form_dat2$interval),]$datetime-minutes(15), 
#                                                                    form_dat2[is.na(form_dat2$interval),]$datetime)
form_dat2<-form_dat2%>%
  # g. convert to meters if units are in feet or cm
  mutate(depth2=case_when(
    unit%in%c("feet","ft")~ depth/3.2808, 
    unit%in%c("cm")~ depth/100,
    TRUE~ depth),
    unit="m")