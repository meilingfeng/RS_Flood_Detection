

## Script goals: 
# Evaluate how well different satellite-based flood indicators predict when loggers are flooded vs not flooded
# Assess how flood detection accuracy changes based on the depth of flooding


# Prerequisite scripts: 03b_Format_logger_data, 03a_Format_remote_sensing_variables, 03c_Align_logger_RS_data

#Load packages
packages <- c('tidyverse','sf','viridis','patchwork','rje','PresenceAbsence','pROC','gbm','dismo')
invisible(lapply(packages, library, character.only = TRUE))

library(tidyverse)
library(ranger)
library(randomForest)#https://www.stat.berkeley.edu/~breiman/RandomForests/cc_home.htm

Dir<-"D:/Dissertation/02_ch_flood_risk_detection/"

## 1. Load data  -------------  
# HLS indicators joined to logger measurements based on timestamps within 15 minutes of each other
hls_join<-read.csv(paste0(Dir,"Derived Data/Aligned_logger_satellite_data/hls_logger_join.csv"))%>%
  mutate(satellite_date=ymd(satellite_date))
# sentinel 1 indicators joined to logger measurements based on timestamps within 15 minutes of each other
sent_join<-read.csv(paste0(Dir,"Derived Data/Aligned_logger_satellite_data/sent_logger_join.csv"))%>%
  mutate(satellite_date=ymd(satellite_date))
# PALSAR indicators joined to logger measurements based on timestamps within 15 minutes of each other
pal_join<-read.csv(paste0(Dir,"Derived Data/Aligned_logger_satellite_data/pal_logger_join.csv"))%>%
  mutate(satellite_date=ymd(satellite_date))
#max NDVI per month at each logger
ndvi<-read.csv(paste0(Dir,"Derived Data/satellite_flood_indicators/monthly_NDVI_atloggers_2016_2024.csv"))


## 2. Organize model datasets  -------------  

# list of potential variables per satellite sensor
hls_vars<-c('FLATS_plus','NDWIxu','NDWImcf','TCWet','WIfisher','RED','BLUE','GREEN',"NIR","SWIR1","SWIR2")
pal_vars<-c('HH','HV','HH_HV')
sent_vars<-c('VV_smoothed50','VH_smoothed50','VV_VH_smoothed50')  # common practice is 50m or 5 cell smooth.
# list the environmental parameters we need to account for
environ_vars<-c('NDVI','elevation_mllw','doy')# Day of year? elevation?
# list the sensor specific confounding factors we need to account for
pal_sens_vars<-c('orbitNum')
sent_sens_vars<-c('orbitNum','angle')
opt_sens_vars<-c('redgreen_ratio')#ratio of red/green bands (captures variation in water quality)


#For each dataset, 
# add monthly NDVI 
hls_join<-hls_join%>%
  dplyr::select(-NDVI)%>%
  left_join(ndvi,by=c("logger","year","month"))%>%
  # create the flooding response (flooded or not)
  # create DOY variable
  mutate(flooded=ifelse(surf_depth>=0,1,0),
         doy = yday(satellite_date))%>%
  dplyr::filter(!is.na(NDVI))

sent_join<-sent_join%>%
  left_join(ndvi,by=c("logger","year","month"))%>%
  mutate(flooded=ifelse(surf_depth>=0,1,0),
         doy = yday(satellite_date))%>%
  dplyr::filter(!is.na(NDVI))

pal_join<-pal_join%>%
  left_join(ndvi,by=c("logger","year","month"))%>%
  mutate(flooded=ifelse(surf_depth>=0,1,0),
         doy = yday(satellite_date))%>%
  dplyr::filter(!is.na(NDVI))


#check balance of flooding response
hls_join%>%
  count(flooded) #3x

pal_join%>%
  count(flooded)#13x

sent_join%>%
  count(flooded)#3x
# very imbalanced, sample the same number of dry observations as flooded
hls_flood_n<-hls_join%>%filter(flooded==1)%>%nrow()
hls_flood_n_60<-floor((hls_flood_n*60)/40) # do 60 / 40 ratio so its more balanced but not dropping too many samples
hls_join_dry_subset<-hls_join%>%filter(flooded==0)
hls_join_dry_subset<-hls_join_dry_subset[sample(nrow(hls_join_dry_subset),hls_flood_n_60), ]
hls_join_balanced<-hls_join%>%
  filter(flooded==1)%>%
  rbind(hls_join_dry_subset)

sent_flood_n<-sent_join%>%filter(flooded==1)%>%nrow()
sent_flood_n_60<-floor((sent_flood_n*60)/40)
sent_join_dry_subset<-sent_join%>%filter(flooded==0)
sent_join_dry_subset<-sent_join_dry_subset[sample(nrow(sent_join_dry_subset),sent_flood_n_60), ]
sent_join_balanced<-sent_join%>%
  filter(flooded==1)%>%
  rbind(sent_join_dry_subset)

pal_flood_n<-pal_join%>%filter(flooded==1)%>%nrow()
pal_flood_n_60<-floor((pal_flood_n*60)/40)
pal_join_dry_subset<-pal_join%>%filter(flooded==0)
pal_join_dry_subset<-pal_join_dry_subset[sample(nrow(pal_join_dry_subset),pal_flood_n_60), ]
pal_join_balanced<-pal_join%>%
  filter(flooded==1)%>%
  rbind(pal_join_dry_subset)



## 3. Divide into testing and training data  -------------  
# LOO cross validation since sample size is small for the palsar data (might need to increase sample size with NOAA)
set.seed(123)
k<-10 # number of partitions to make (10 comes to 10% withheld for validation)
hls_join_balanced$group<-kfold(hls_join_balanced,k)
sent_join_balanced$group<-kfold(sent_join_balanced,k)
pal_join_balanced$group<-kfold(pal_join_balanced,k)

hls_join$group<-kfold(hls_join,k)
sent_join$group<-kfold(sent_join,k)
pal_join$group<-kfold(pal_join,k)

#check balance between nests and background points in each partition 
table(sent_join_balanced$flooded,sent_join_balanced$group) # stays mostly well balanced
table(pal_join_balanced$flooded,pal_join_balanced$group)



## 4. Build BRTs -------------


# select all predictors and response
hls_dat_brt_balanced<-hls_join_balanced%>%dplyr::select("logger","datetime","surf_depth","flooded","group",all_of(hls_vars),all_of(opt_sens_vars),all_of(environ_vars))
#rename(`Elevation`=elevation_mllw,`Tidal restriction`=tideres, `NAIP bands principal component 2`=pc2,`NAIP bands principal component 3`=pc3,
#       `Change in UVVR`=uvvr_diff, `Mean UVVR`=uvvr_mean,
#       `Proportion high marsh`=HIMARSH,Latitude=latitude)
sent_dat_brt_balanced<-sent_join_balanced%>%dplyr::select("logger","datetime","surf_depth","flooded","group",all_of(sent_vars),all_of(sent_sens_vars),all_of(environ_vars))
#rename(`Elevation`=elevation,`Tidal restriction`=tideres, `NAIP bands principal component 2`=pc2,`NAIP bands principal component 3`=pc3,
#       `Change in UVVR`=uvvr_diff, `Mean UVVR`=uvvr_mean,
#       `Proportion high marsh`=HIMARSH,Latitude=latitude)
pal_dat_brt_balanced<-pal_join_balanced%>%dplyr::select("logger","datetime","surf_depth","flooded","group",all_of(pal_vars),all_of(pal_sens_vars),all_of(environ_vars))


hls_dat_brt<-hls_join%>%dplyr::select("logger","datetime","surf_depth","flooded","group",all_of(hls_vars),all_of(opt_sens_vars),all_of(environ_vars))
#rename(`Elevation`=elevation_mllw,`Tidal restriction`=tideres, `NAIP bands principal component 2`=pc2,`NAIP bands principal component 3`=pc3,
#       `Change in UVVR`=uvvr_diff, `Mean UVVR`=uvvr_mean,
#       `Proportion high marsh`=HIMARSH,Latitude=latitude)
sent_dat_brt<-sent_join%>%dplyr::select("logger","datetime","surf_depth","flooded","group",all_of(sent_vars),all_of(sent_sens_vars),all_of(environ_vars))
#rename(`Elevation`=elevation,`Tidal restriction`=tideres, `NAIP bands principal component 2`=pc2,`NAIP bands principal component 3`=pc3,
#       `Change in UVVR`=uvvr_diff, `Mean UVVR`=uvvr_mean,
#       `Proportion high marsh`=HIMARSH,Latitude=latitude)
pal_dat_brt<-pal_join%>%dplyr::select("logger","datetime","surf_depth","flooded","group",all_of(pal_vars),all_of(pal_sens_vars),all_of(environ_vars))


## 2. Train and evaluate models -------------
#Create objects to hold BRT parameters for each fold, for each satellite
n.tree.perSat<-list() # number of trees of optimized BRT
lr.perSat<-list() #learning rate of optimized BRT
contrib.perSat<-list() #variable contribution
fit_vs_var.perSat<-list() #fitted values vs predictor
d.brt.perSat<-list() #true and predicted flooding


#for each satellite
sat_list<-list(hls_dat_brt,sent_dat_brt,pal_dat_brt)
sat_list_balanced<-list(hls_dat_brt_balanced,sent_dat_brt_balanced,pal_dat_brt_balanced)
for(s in 1:length(sat_list)){
  dat_brt<-sat_list[[s]]
  dat_brt_balanced<-sat_list_balanced[[s]]
  #Create objects to hold BRT parameters for each fold
  n.tree<-c() # number of trees of optimized BRT
  lr<-c() #learning rate of optimized BRT
  contrib<-list() #variable contribution
  fit_vs_var_list<-list() #fitted values vs predictor
  d.brt<-list() #true and predicted flooding
  
  
  #for each fold of the data...
  for(i in 1:k){ 
    # a) divide into testing and training
    dat_train<-dat_brt[dat_brt$group!=i,]%>%dplyr::select(-group,-logger,-datetime,-surf_depth)
    dat_test<-dat_brt[dat_brt$group==i,]%>%dplyr::select(-group,-logger,-datetime,-surf_depth)
    
    dat_train_bal<-dat_brt_balanced[dat_brt_balanced$group!=i,]%>%dplyr::select(-group,-logger,-datetime,-surf_depth)
    dat_test_bal<-dat_brt_balanced[dat_brt_balanced$group==i,]%>%dplyr::select(-group,-logger,-datetime,-surf_depth)
    
    # b) build RF
    #tune the mtry (number of randomly chosen candidate predictor variables for eacch tree)- tuning is based on imrpovement in OOB error
    set.seed(123)
    opt.mtry<-as.data.frame(as.matrix(tuneRF(x=dat_train[,-1],y=as.factor(dat_train[,1]), n.tree=50)))%>%
      dplyr::filter(OOBError==min(OOBError))#doBest runs a forest using the optimal mtry found
    opt.mtry.bal<-as.data.frame(as.matrix(tuneRF(x=dat_train_bal[,-1],y=as.factor(dat_train_bal[,1]), n.tree=50)))%>%
      dplyr::filter(OOBError==min(OOBError))#doBest runs a forest using the optimal mtry found
    ## Using balanced data 60/40 dry/flooded
    set.seed(123)
    rf.bal<-randomForest(as.factor(flooded)~., data= dat_train_bal, importance=T, xtest=dat_test_bal[,-1], mtry=opt.mtry.bal$mtry[1])
    
    ## Using weights: make flooded rows have 3 times larger weights than dry rows
    flood_wt <- ifelse(dat_train$flooded == 1, 20, 1 ) 
    set.seed(123)
    rf.wt <- randomForest(as.factor(flooded)~., data= dat_train, importance=T, , xtest=dat_test[,-1], mtry=opt.mtry$mtry[1], weights=flood_wt)
    
    #balancing the data works best at lowering misclassification of flooding for the small sample size dataset (PALSAR). The unbalanced data makes it so flooded rows arent even included in the OOB tests sometimes
    