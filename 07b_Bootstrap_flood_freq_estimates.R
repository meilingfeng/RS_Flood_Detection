
library(tidyverse)
library(tuneRanger)
library(ranger)

Dir<-"D:/Dissertation/02_ch_flood_risk_detection/"

## 1. Load files and objects -------------------
# Monthly flood patterns at loggers
monthly_flood_dat<-read.csv(paste0(Dir,"Derived Data/04_logger_evaluation_datasets/logger_monthly_flood_freq_15.csv"))%>%
  separate(time_interval,
           into = c("start", "end"),
           sep = "--") %>%
  mutate(
    time_interval = interval(
      ymd_hms(start),
      ymd_hms(end)
    )
  )%>%
  dplyr::select(-start,-end)

# Flood depth/occurence model independent variables
hls_vars<-c('FLATS_plus','NDWIxu','NDWImcf','TCWet','WIfisher','RED','BLUE','GREEN',"NIR","SWIR1","SWIR2")
pal_vars<-c('HH','HV','HH_HV')
sent_vars<-c('VV_smoothed50','VH_smoothed50','VV_VH_smoothed50')  # common practice is 50m or 5 cell smooth.
station_vars<-c('surf_depth_noaa_15') 
# list of aux variables that could affect flooding
aux_vars<-c('elevation_mllw_15','doy','year','time_since_moon',"lat")# Day of year? year (SLR)? elevation?
# list of sensor specific confounding factors we need to account for
sent_confound_vars<-c('angle','NDVI')# view angle affects the amount of backscatter, NDVI or veg structure also affects backscatter and optical radiation
pal_confound_vars<-c('NDVI')
opt_confound_vars<-c('redgreen_ratio','NDVI')#ratio of red/green bands (captures variation in water quality)


# Tide station water level time series at loggers (lags/leads applied)
station_join<-read.csv(paste0(Dir,"Derived Data/03_station_flood_estimates/station_flood_timeseries.csv"))%>%
  mutate(datetime=ifelse(nchar(datetime)<=10,paste0(datetime, "00:00:00"),datetime),
         datetime=ymd_hms(datetime),
         surf_depth_cap_15=ifelse(surf_depth_15<0,0,surf_depth_15))%>%
  select(logger,site,datetime,tide_label,surf_depth_cap_15,flooded_15,station_vars)
# station dat is slightly less than the logger dat because we removed the ends of the logger TS without lag or lead times


# HLS indicators joined to logger measurements based on timestamps within 15 minutes of each other
hls_join<-read.csv(paste0(Dir,"Derived Data/05_Aligned_logger_satellite_data/hls_logger_join.csv"))%>%
  mutate(datetime=ifelse(nchar(datetime_rs)<=10,paste0(datetime_rs, "00:00:00"),datetime_rs),
         datetime=ymd_hms(datetime_rs),
         surf_depth_cap_15=ifelse(surf_depth_15<0,0,surf_depth_15))%>%
  dplyr::select(logger,site,datetime,tide_label,surf_depth_cap_15,flooded_15,all_of(hls_vars),redgreen_ratio)

# sentinel 1 indicators joined to logger measurements based on timestamps within 15 minutes of each other
sent_join<-read.csv(paste0(Dir,"Derived Data/05_Aligned_logger_satellite_data/sent_logger_join.csv"))%>%
  mutate(datetime=ifelse(nchar(datetime_rs)<=10,paste0(datetime_rs, "00:00:00"),datetime_rs),
         datetime=ymd_hms(datetime_rs),
         surf_depth_cap_15=ifelse(surf_depth_15<0,0,surf_depth_15))%>%
  dplyr::select(logger,site,datetime,tide_label,surf_depth_cap_15,flooded_15,all_of(sent_vars),angle)

# PALSAR indicators joined to logger measurements based on timestamps within 15 minutes of each other
pal_join<-read.csv(paste0(Dir,"Derived Data/05_Aligned_logger_satellite_data/pal_logger_join.csv"))%>%
  mutate(datetime=ifelse(nchar(datetime_rs)<=10,paste0(datetime_rs, "00:00:00"),datetime_rs),
         datetime=ymd_hms(datetime_rs),
         surf_depth_cap_15=ifelse(surf_depth_15<0,0,surf_depth_15))%>%
  dplyr::select(logger,site,datetime,tide_label,surf_depth_cap_15,flooded_15,all_of(pal_vars))





# Flood depth/occurrence model data sets for each satellite and tide stations
hls_mod_dat<-read.csv(paste0(Dir,"Derived Data/07_Flood_detection_model_datasets/hls_flood_detection_dataset_15.csv"))
sent_mod_dat<-read.csv(paste0(Dir,"Derived Data/07_Flood_detection_model_datasets/sent_flood_detection_dataset_15.csv"))
pal_mod_dat<-read.csv(paste0(Dir,"Derived Data/07_Flood_detection_model_datasets/pal_flood_detection_dataset_15.csv"))
station_mod_dat<-read.csv(paste0(Dir,"Derived Data/07_Flood_detection_model_datasets/station_flood_detection_dataset_15.csv"))%>%
  dplyr::select(-NDVI)


# Monthly NDVI per logger
ndvi<-read.csv(paste0(Dir,"Derived Data/02_satellite_flood_indicators/monthly_NDVI_atloggers_2016_2024.csv"))


# high tide dates (new and full moons)
tide<-read.csv(paste0(Dir,"Data/Environmental_Covariates/full_new_moon_dates_2011_2025.csv"))%>%
  mutate(date=mdy(date))%>%
  #create time intervals between spring tides
  arrange(date)%>%
  mutate(lead=lead(date))%>%
  filter(!is.na(lead))%>%
  ungroup()%>%
  dplyr::select(date,lead)

  # create a list of dates between each moon date 
tide.dates<-list()
for(i in 1:nrow(tide)){
  temp<-seq(tide[i,]$date, tide[i,]$lead, by="days")
  # pair each date with each spring tide date
  tide.dates[[i]]<-data.frame(moon.date=rep(tide[i,]$date,length(temp)),date=temp)
}
tide.dat<-do.call("rbind",tide.dates)


tide.dat<-tide.dat%>%
  # subtract the spring tide date from all "between" dates to get days since the last spring tide for each date
  mutate(time_since_moon=date-moon.date)%>%
  distinct(date,.keep_all = T)%>%
  mutate(time_since_moon=ifelse(date%in%tide$date,0,time_since_moon))%>%
  dplyr::select(-moon.date)%>%
  mutate(time_since_moon=as.numeric(time_since_moon))


# binary prediction thresholds for predicting flood occurrence
thres_df<-read.csv(paste0(Dir,"Derived Data/Tables/flood_detection_evaluation.csv"))%>%
  filter(Model=="Full model")%>%
  dplyr::select(Data_source,thresh)
thresh<-c()
thresh[1]<-thres_df[thres_df$Data_source=="Optical",]$thresh
thresh[2]<-thres_df[thres_df$Data_source=="C-band SAR",]$thresh
thresh[3]<-thres_df[thres_df$Data_source=="L-band SAR",]$thresh
thresh[4]<-thres_df[thres_df$Data_source=="Tide station",]$thresh


## 2. get all satellite and station observations in monthly logger periods -------------------
pred_dat<-list(hls_join,sent_join,pal_join,station_join)
names(pred_dat)<-c("hls","sent","pal","station")
pred_dat2<-map(pred_dat,function(x){
  x%>%
    left_join(monthly_flood_dat%>%
                distinct(site,logger,time_interval,monitoring_period,elevation_mllw_15,month_year,lat),
              by=c("site","logger"))%>%
    filter(datetime%within%time_interval)%>%
    #remove any duplicate images that were applied twice to logger time stamps within the same 15 minute period (eg loggers with 5-10min res)
    group_by(logger,datetime)%>%  
    slice(1)%>% #keep the first row
    ungroup()
})





## 3. Bootstrap monthly flood patterns based on satellites and stations ------------
# Bootstrapping allows us to incorporate uncertainty from the flood depth/occurrence models
# It also allows us to measure the uncertainty in our estimated flood patterns due to the depth/occurrence predictions

#### 3a) Add independent variables to satellite/station observations within monthly periods ----
pred_dat3<-map(pred_dat2,function(x){
 
  temp<-x%>%
    mutate(
# add day of year and year
      doy = yday(datetime),
      year = year(datetime),
      month= month(datetime),
      date=date(datetime))
  
# add monthly mean NDVI per logger
  temp<-temp%>%
    left_join(ndvi,by=c("logger","year","month"))%>%
    mutate(NDVI=round(NDVI,1))
# add days since last new/full moon
  temp<-temp%>%
    left_join(tide.dat,by=c("date")) 
  
  return(temp)
})



# remove rows from satellite datasets missing NDVI since we need it for prediction
pred_dat4<-map(pred_dat3,function(x){
  x%>%dplyr::filter(!is.na(NDVI))
})
pred_dat4[[4]]<-pred_dat3[[4]]#add back the station dataset



# select all independent variables for modeling
pred_dat4[["hls"]]<-pred_dat4[["hls"]]%>%dplyr::select("logger","datetime", "monitoring_period","month_year","tide_label","surf_depth_cap_15","flooded_15",
                                                all_of(hls_vars),all_of(opt_confound_vars),all_of(aux_vars))

pred_dat4[["sent"]]<-pred_dat4[["sent"]]%>%dplyr::select("logger","datetime","monitoring_period","month_year","tide_label","surf_depth_cap_15","flooded_15",
                                                  all_of(sent_vars),all_of(sent_confound_vars),all_of(aux_vars))

pred_dat4[["pal"]]<-pred_dat4[["pal"]]%>%dplyr::select("logger","datetime","monitoring_period","month_year","tide_label","surf_depth_cap_15","flooded_15",
                                                all_of(pal_vars),all_of(pal_confound_vars),all_of(aux_vars))

pred_dat4[["station"]]<-pred_dat4[["station"]]%>%dplyr::select("logger","datetime","monitoring_period","month_year","tide_label","surf_depth_cap_15","flooded_15",
                                                        all_of(station_vars),all_of(aux_vars))





#### 3b) Build flood depth/occurrence models ----

# Create objects to hold results across boots for each data source
occur_pred_all<-list()
depth_pred_all<-list()

# Specify number of iterations
k<-100

# For each data source
mod_dat_list<-list(hls_mod_dat,sent_mod_dat,pal_mod_dat,station_mod_dat)
for(s in 1:length(mod_dat_list)){
  
  # model training data for source s
  dat<-mod_dat_list[[s]]
  # monthly data to predict to for source s
  pred_dat<-pred_dat4[[s]]
  
  # bootstrap model training data
  boots <- replicate(
    k,
    dat[sample(nrow(dat), nrow(dat), replace = TRUE), ],
    simplify = FALSE
  )
  
  # objects to hold predictions across bootstraps
  occur_pred<-list()
  depth_pred<-list()
  
  # Then for each bootstrap,
  for(i in 1:k){
    ## Tune RF parameters
        # For flood occurrence 
    set.seed(123)
    res_occur <- as.data.frame(tuneMtryFast(factor(flooded_15, levels=c(0,1)) ~ ., 
                                      data=boots[[i]]%>%
                                        dplyr::select(-group,-logger,-datetime,-surf_depth_cap_15), 
                                      stepFactor = 1.5))%>%
      arrange(OOBError) #proportion misclassified
    
        # For flood depth 
    set.seed(123)
    res_depth <- as.data.frame(tuneMtryFast(surf_depth_cap_15 ~ ., 
                                            data=boots[[i]]%>%
                                              dplyr::select(-group,-logger,-datetime,-flooded_15), 
                                            stepFactor = 1.5))%>%
      arrange(OOBError)#MSE
    
  
  
  
    ## Build model
        # For flood occurrence
    set.seed(123)
    rf_occur<-ranger(formula =  factor(flooded_15, levels=c(0,1)) ~ ., 
                           data = boots[[i]]%>%dplyr::select(-group,-logger,-datetime,-surf_depth_cap_15),
                           importance = "permutation",
                           probability = TRUE,# set to false to get binary classes instead of probabilities
                           replace = TRUE, 
                           mtry=res_occur$mtry[1])# number of variables to select for each tree
        # For flood depth
    set.seed(123)
    rf_depth<-ranger(formula =  surf_depth_cap_15 ~ ., 
                     data = boots[[i]]%>%dplyr::select(-group,-logger,-datetime,-flooded_15),
                     importance = "permutation",
                     probability = FALSE,
                     replace = TRUE, 
                     mtry=res_depth$mtry[1])# number of variables to select for each tree
 
  


    ## Predict to monthly time series data 
        # For flood occurrence

       occur_pred[[i]] <- predict(rf_occur, pred_dat%>%
                                    dplyr::select(-logger,-datetime,-month_year,-tide_label,-monitoring_period,-surf_depth_cap_15,-flooded_15), 
                                  type="response")[["predictions"]][,2]
       
       # get threshold for binary classification based on MCC-F1 curve 
       # (less sensitive to unbalanced data which can inflate performance base on common class [Cao, Chicco, and Hoffman 2020])
       #occur_pred[[i]][occur_pred[[i]]>=thresh[s]]<-1
       #occur_pred[[i]][occur_pred[[i]]<thresh[s]]<-0

        # For flood depth
      depth_pred[[i]]  <- round(predict(rf_depth, pred_dat%>%
                                    dplyr::select(-logger,-datetime,-month_year,-tide_label,-monitoring_period,-surf_depth_cap_15,-flooded_15), 
                                  type="response")[["predictions"]]*100)
 
      #print progress
      print(paste0("------------------- Source ",s," Boot ",i," of ",k, " ",(i/k)*100,"%-----------------------"))   
  } # end boot strap loop
  
# add bootstrapped predictions for each source to a list 
  occur_pred_all[[s]]<-occur_pred
  depth_pred_all[[s]]<-depth_pred
  
}# end loop through sources
    
 
 

#### 3c) Calculate monthly flood patterns ----



# Calculate flooding frequency from bootstrapped model predictions
flooding_freq_list<-map2(pred_dat4,occur_pred_all,function(x,y){

  # add bootstrapped preds to the prediction datasets for each source
  preds<-do.call('cbind',y)
  colnames(preds) <- paste0("boot_", seq_len(ncol(preds)))

  temp<-cbind(x,preds)%>%
      group_by(logger,month_year,monitoring_period,tide_label)%>%
      arrange(datetime)%>%
  # remove image observations within 15 minutes of each other so frequencies arent all from one point in time
      mutate(flag_15=ifelse(as.numeric(abs(datetime-lag(datetime)),units="mins")<15&!is.na(as.numeric(abs(datetime-lag(datetime)),units="mins")),1,0))%>%
      filter(flag_15!=1)%>%
      dplyr::select(-flag_15)%>%
      ungroup()

  # summarise monthly patterns for each bootstrap
  monthly_freq <- temp %>%
    pivot_longer(
      starts_with("boot_"),
      names_to = "bootstrap",
      values_to = "flood_occur_preds"
    ) %>%
    group_by(logger,month_year,monitoring_period,tide_label,bootstrap)%>%
    summarise(
      n_images=n(),
      flood_frequency = round(mean(flood_occur_preds),2)*100
    )%>%
    ungroup()
  
  # get mean and CIs across bootstraps
  monthly_freq <- monthly_freq %>%
    group_by(logger,month_year,monitoring_period,tide_label) %>%
    summarise(
      n_images=mean(n_images),
      mean_frequency = mean(flood_frequency),
      lower_frequency = quantile(flood_frequency, 0.025),
      upper_frequency = quantile(flood_frequency, 0.975)
    )
  return(monthly_freq)
}
)


# Calculate max flooding depth from bootstrapped model predictions
max_depth_list<-map2(pred_dat4,depth_pred_all,function(x,y){
  
  # add bootstrapped preds to the monthly datasets for each source
  preds<-do.call('cbind',y)
  colnames(preds) <- paste0("boot_", seq_len(ncol(preds)))
  
  temp<-cbind(x,preds)%>%
    group_by(logger,month_year,monitoring_period,tide_label)%>%
    arrange(datetime)%>%
  # remove image observations within 15 minutes of each other so frequencies arent all from one point in time
    mutate(flag_15=ifelse(as.numeric(abs(datetime-lag(datetime)),units="mins")<15&!is.na(as.numeric(abs(datetime-lag(datetime)),units="mins")),1,0))%>%
    filter(flag_15!=1)%>%
    dplyr::select(-flag_15)%>%
    ungroup()
  
  # summarise monthly patterns for each bootstrap
  max_depth <- temp %>%
    pivot_longer(
      starts_with("boot_"),
      names_to = "bootstrap",
      values_to = "flood_depth_preds"
    ) %>%
    group_by(logger,month_year,monitoring_period,tide_label,bootstrap)%>%
    summarise(
      max_depth=max(flood_depth_preds),
      max_depth=ifelse(max_depth<0,0,max_depth)
    )%>%
    ungroup()
  
  # get mean and CIs across bootstraps
  max_depth <- max_depth %>%
    group_by(logger,month_year,monitoring_period,tide_label) %>%
    summarise(
      mean_max_depth = mean(max_depth),
      lower_max_depth = quantile(max_depth, 0.025),
      upper_max_depth = quantile(max_depth, 0.975)
    )
  return(max_depth)
}
)



# Combine pattern variables into one dataframe, rename pattern variables with data source prefix
flooding_freq_list2<-map2(flooding_freq_list,c("_hls","_sent","_pal","_station"),function(x,y){
  x%>%rename(!!paste0("n_images",y) := n_images,
             !!paste0("mean_frequency",y) := mean_frequency,
             !!paste0("lower_frequency",y) := lower_frequency,
             !!paste0("upper_frequency",y) := upper_frequency)
}
)
max_depth_list2<-map2(max_depth_list,c("_hls","_sent","_pal","_station"),function(x,y){
  x%>%rename(!!paste0("mean_max_depth",y) := mean_max_depth,
             !!paste0("lower_max_depth",y) := lower_max_depth,
             !!paste0("upper_max_depth",y) := upper_max_depth)
}
)
flood_patterns_list<-map2(flooding_freq_list2,max_depth_list2,function(x,y){
  left_join(x,y,by=c("logger","month_year","monitoring_period","tide_label"))
}
)


# Also test whether combining images across satellites improves temporal res and accuracy
  # For flooding frequency
    # add bootstrapped preds to the monthly datasets for each source
all_sat_occur_preds<-map2(pred_dat4[1:3],occur_pred_all[1:3],function(x,y){
  preds<-do.call('cbind',y)
  colnames(preds) <- paste0("boot_", seq_len(ncol(preds)))
  temp<-cbind(x,preds)%>%
    dplyr::select(logger,datetime,tide_label,monitoring_period,month_year,starts_with("boot_"))
})
    # combine predictions across satellite sensors
combined_sat_occur_preds<-do.call('rbind',all_sat_occur_preds)%>%
  group_by(logger,month_year,monitoring_period,tide_label)%>%
  arrange(datetime)%>%
    # remove image observations within 15 minutes of each other so frequencies arent all from one point in time
  mutate(flag_15=ifelse(as.numeric(abs(datetime-lag(datetime)),units="mins")<15&!is.na(as.numeric(abs(datetime-lag(datetime)),units="mins")),1,0))%>%
  filter(flag_15!=1)%>%
  dplyr::select(-flag_15)%>%
  ungroup()

    # summarise monthly patterns for each bootstrap
combined_sat_freq <- combined_sat_occur_preds %>%
  pivot_longer(
    starts_with("boot_"),
    names_to = "bootstrap",
    values_to = "flood_occur_preds"
  ) %>%
  group_by(logger,month_year,monitoring_period,tide_label,bootstrap)%>%
  summarise(
    n_images_allSat=n(),
    flood_frequency_allSat = round(mean(flood_occur_preds),2)*100
  )%>%
  ungroup()

    # get mean and CIs across bootstraps
combined_sat_freq <- combined_sat_freq %>%
  group_by(logger,month_year,monitoring_period,tide_label) %>%
  summarise(
    n_images_allSat=mean(n_images_allSat),
    mean_freq_allSat = mean(flood_frequency_allSat),
    lower_freq_allSat = quantile(flood_frequency_allSat, 0.025),
    upper_freq_allSat = quantile(flood_frequency_allSat, 0.975)
  )



  # For max flood depth
    # add bootstrapped preds to the monthly datasets for each source
all_sat_depth_preds<-map2(pred_dat4[1:3],depth_pred_all[1:3],function(x,y){
  preds<-do.call('cbind',y)
  colnames(preds) <- paste0("boot_", seq_len(ncol(preds)))
  temp<-cbind(x,preds)%>%
    dplyr::select(logger,datetime,tide_label,monitoring_period,month_year,starts_with("boot_"))
})
    # combine predictions across satellite sensors
combined_sat_depth_preds<-do.call('rbind',all_sat_depth_preds)%>%
  group_by(logger,month_year,monitoring_period,tide_label)%>%
  arrange(datetime)%>%
    # remove image observations within 15 minutes of each other so frequencies arent all from one point in time
  mutate(flag_15=ifelse(as.numeric(abs(datetime-lag(datetime)),units="mins")<15&!is.na(as.numeric(abs(datetime-lag(datetime)),units="mins")),1,0))%>%
  filter(flag_15!=1)%>%
  dplyr::select(-flag_15)%>%
  ungroup()

    # summarise monthly patterns for each bootstrap
combined_sat_max_depth <- combined_sat_depth_preds %>%
  pivot_longer(
    starts_with("boot_"),
    names_to = "bootstrap",
    values_to = "max_depth_preds"
  ) %>%
  group_by(logger,month_year,monitoring_period,tide_label,bootstrap)%>%
  summarise(
    max_depth_allSat=max(max_depth_preds),
    max_depth_allSat=ifelse(max_depth_allSat<0,0,max_depth_allSat)
  )%>%
  ungroup()

    # get mean and CIs across bootstraps
combined_sat_max_depth <- combined_sat_max_depth %>%
  group_by(logger,month_year,monitoring_period,tide_label) %>%
  summarise(
    mean_max_depth_allSat = mean(max_depth_allSat),
    lower_max_depth_allSat = quantile(max_depth_allSat, 0.025),
    upper_max_depth_allSat = quantile(max_depth_allSat, 0.975)
  )


flood_patterns_combined_sat<-left_join(combined_sat_freq,
                                       combined_sat_max_depth,
                                       by=c("logger","month_year","monitoring_period","tide_label"))




# Add to logger data to quantify accuracy of flood pattern estimates
monthly_flood_dat_with_est<-monthly_flood_dat%>%
  left_join(flood_patterns_list[[1]],by=c("logger","monitoring_period","tide_label","month_year"))%>%
  left_join(flood_patterns_list[[2]],by=c("logger","monitoring_period","tide_label","month_year"))%>%
  left_join(flood_patterns_list[[3]],by=c("logger","monitoring_period","tide_label","month_year"))%>%
  left_join(flood_patterns_list[[4]],by=c("logger","monitoring_period","tide_label","month_year"))%>%
  left_join(flood_patterns_combined_sat,by=c("logger","monitoring_period","tide_label","month_year"))
    



# Write to file
write.csv(monthly_flood_dat_with_est,paste0(Dir,"Derived Data/Monthly_flood_patterns/monthly_flood_patterns_log_and_preds_15.csv"),row.names = F)





