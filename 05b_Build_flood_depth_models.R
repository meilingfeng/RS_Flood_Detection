

## Script goals: 
# Evaluate how well different satellite-based flood indicators predict when loggers are flooded vs not flooded
# Assess how flood detection accuracy changes based on the depth of flooding


# Prerequisite scripts: 03b_Format_logger_data, 03a_Format_remote_sensing_variables, 03c_Align_logger_RS_data

#Load packages
library(tidyverse)
library(ranger)
library(tuneRanger)


Dir<-"D:/Dissertation/02_ch_flood_risk_detection/"

## 1. Preparation  -------------  
# Load datasets for each source
hls_dat_brt<-read.csv(paste0(Dir,"Derived Data/07_Flood_detection_model_datasets/hls_flood_detection_dataset_15.csv"))
sent_dat_brt<-read.csv(paste0(Dir,"Derived Data/07_Flood_detection_model_datasets/sent_flood_detection_dataset_15.csv"))
pal_dat_brt<-read.csv(paste0(Dir,"Derived Data/07_Flood_detection_model_datasets/pal_flood_detection_dataset_15.csv"))
station_dat_brt<-read.csv(paste0(Dir,"Derived Data/07_Flood_detection_model_datasets/station_flood_detection_dataset_15.csv"))


# flooding measures from each data source
hls_vars<-c('FLATS_plus','NDWIxu','NDWImcf','TCWet','WIfisher','RED','BLUE','GREEN',"NIR","SWIR1","SWIR2")
pal_vars<-c('HH','HV','HH_HV')
sent_vars<-c('VV_smoothed50','VH_smoothed50','VV_VH_smoothed50')  # common practice is 50m or 5 cell smooth.
station_vars<-c('surf_depth_noaa_15') 
# list of baseline variables- factors related to flooding risk
aux_vars<-c('elevation_mllw_15','doy','year','time_since_moon','lat')# Day of year? year (SLR)? elevation?
# list of sensor specific confounding factors we need to account for
sent_confound_vars<-c('angle','NDVI')# view angle affects the amount of backscatter, NDVI or veg structure also affects backscatter and optical radiation
pal_confound_vars<-c('NDVI')
opt_confound_vars<-c('redgreen_ratio','NDVI')#ratio of red/green bands (captures variation in water quality)


#create tables with only aux vars (elevation, doy, year, NDVI) for baseline models
hls_dat_brt_auxonly<-hls_dat_brt%>%dplyr::select(-all_of(hls_vars),-redgreen_ratio)
sent_dat_brt_auxonly<-sent_dat_brt%>%dplyr::select(-all_of(sent_vars),-angle)
pal_dat_brt_auxonly<-pal_dat_brt%>%dplyr::select(-all_of(pal_vars))
station_dat_brt_auxonly<-station_dat_brt%>%dplyr::select(-all_of(station_vars))

# function to calculate partial dependence for a single predictor
source("C:/Users/mefen/OneDrive/Documents/Github/UConn_Dissertation/CH2_RS_Flood_Detection/Functions/Calculate.Partial.Dep.R")


## 2. Build Random Forest classifiers -------------
#https://jemus42.github.io/ranger/reference/ranger.html; https://arxiv.org/pdf/1804.03515 tuning parameters (Probst et al., 2019) - in general, RFs dont need much tuning, default params are good and dont lead to much imrpovement when changed.
# parameters:
# should specify:
# number of trees (more is always better, especially with small datasets where each tree is more distinct, more trees stabilizes var importance estimates)
# number of randomly drawn candidate vars (mtry) (want to optimize so trees are uncorrelated but also informative)
# sample size and replacement (also want to balance uncorrelation and accuracy of trees)
# node size
# splitting rule (usually based on gini impurity of the resulting nodes for classification)

# can capture non linear and interactions automatically
# gini variable importance is biased towards continuous vars or equal sized categorical vars even if they are unrealted to response var.
# use permutation (random scrambling of vars and testing if it increases OOB)

# Create objects to hold RF results across folds for each data source
contrib.perSat<-list() #variable contribution
fit_vs_var.perSat<-list() #fitted values vs predictor
d.brt.perSat<-list() #true and predicted flooding

# Specify number of folds
k<-10

# For each data source
# Build models using folds of the data to evaluate performance
sat_list<-list(hls_dat_brt,sent_dat_brt,pal_dat_brt,station_dat_brt,
               hls_dat_brt_auxonly,sent_dat_brt_auxonly,pal_dat_brt_auxonly,station_dat_brt_auxonly)

for(s in 1:length(sat_list)){
  
  dat_brt<-sat_list[[s]]
  
  # Objects to hold BRT parameters for each fold
  contrib<-list() #variable contribution
  pd_list<-list() #fitted values vs predictor
  d.brt<-list() #true and predicted flooding
  
  
  # for each fold of the data...
  for(i in 1:k){

#### 2a) divide into testing and training ----
    dat_train<-dat_brt[dat_brt$group!=i,]%>%dplyr::select(-group,-logger,-datetime,-flooded_15)
    dat_test<-dat_brt[dat_brt$group==i,]%>%dplyr::select(-group,-logger,-datetime,-flooded_15)
    


#### 2b) Tune RF parameters ----
    #if running station or baseline models, remove NDVI as an independent var
    if(s%in%c(4:8)){
      set.seed(123)
      res <- as.data.frame(tuneMtryFast(surf_depth_cap_15 ~ ., data=dat_train%>%dplyr::select(-NDVI), stepFactor = 1.5))%>%
        arrange(OOBError)#MSE
    }else{
      set.seed(123)
      res <- as.data.frame(tuneMtryFast(surf_depth_cap_15 ~ ., data=dat_train, stepFactor = 1.5))%>%
        arrange(OOBError)
    }
    
    
    
#### 2c) Build model ----
    #if running station or baseline models, remove NDVI as an independent var
    if(s%in%c(4:8)){
      set.seed(123)
      rf<-ranger(formula =  surf_depth_cap_15 ~ ., 
                 data = dat_train%>%dplyr::select(-NDVI),
                 importance = "permutation",
                 probability = FALSE,
                 replace = TRUE, 
                 mtry=res$mtry[1])# number of variables to select for each tree
    }else{
      set.seed(123)
      rf<-ranger(formula =  surf_depth_cap_15 ~ ., 
                 data = dat_train,
                 importance = "permutation",
                 probability = FALSE,
                 replace = TRUE, 
                 mtry=res$mtry[1])# number of variables to select for each tree
      
    }
    
  
    
#### 2d) Get variable importance ----
    contrib[[i]]<-data.frame(var=names(rf$variable.importance), imp=rf$variable.importance)
    names(contrib[[i]])<-c("var",paste0("F_",i))
    rownames(contrib[[i]])<-NULL
    
    
    
    
#### 2e) Get partial dependence of predictor vars ----
    pd <- NULL
    for (predictor in contrib[[i]]$var) {
      pd <- Calculate.Partial.Dep(predictor, 
                         model = rf,
                         data = dat_train)%>% 
        bind_rows(pd)
    }
    pd_list[[i]]<-pd%>%
      mutate(fold=i)%>%
      rename(var=predictor,y=response)
    
    
    
#### 2f) Predict to test data ----
    # if running station or baseline models, remove NDVI as an independent var
    if(s%in%c(4:8)){
      preds <- predict(rf, dat_test%>%dplyr::select(-NDVI), type="response")[["predictions"]]
    }else{
      preds <- predict(rf, dat_test, type="response")[["predictions"]]
    }
    
    
    # create df of test observations and predictions to evaluate model performance
    d.brt[[i]] <- data.frame(logger=dat_brt[dat_brt$group==i,]$logger,
                             datetime=dat_brt[dat_brt$group==i,]$datetime,
                             NDVI=dat_test$NDVI,
                             obs=dat_test$surf_depth_cap_15, 
                             pred=preds)%>%
      # Then break into depth/veg bins to calculate mean accuracy
      mutate(NDVI_25=round(round(NDVI / 0.25) * 0.25, 1),#rounds values DOWN to the nearest multiple of 0.2
             # look at 5cm depth since it was a tipping point of accuracy in prior studies 
             #  and will give us more samples per bin to estimate mean accuracy
             depth_5cm=round((obs*100)/5)*5) 
    
    
    #Out-of-bag prediction error is calculated as accuracy (proportion of misclassified observations) for classification, 
    # mean squared error (MSE) for regression 
    
    
    #print progress
    print(paste0("------------------- Source ",s," Loop ",i," of ",k, " ",(i/k)*100,"%-----------------------"))
  }  #end loop through k-folds of the data
  
  
  
  

## 3. List results for each satellite --------------------
  contrib.perSat[[s]]<-contrib #variable contribution
  fit_vs_var.perSat[[s]]<-pd_list #fitted values vs predictor
  d.brt.perSat[[s]]<-d.brt #true and predicted flooding
  
} #end loop through satellites  




## 4. Save model outputs --------------------
saveRDS(contrib.perSat,paste0(Dir,"Derived Data/Flood_occurrence_depth_model_outputs/var_contrib_per_source_depth_15.rds"))
saveRDS(fit_vs_var.perSat,paste0(Dir,"Derived Data/Flood_occurrence_depth_model_outputs/partial_dep_per_source_depth_15.rds"))
saveRDS(d.brt.perSat,paste0(Dir,"Derived Data/Flood_occurrence_depth_model_outputs/fit_vs_obs_per_source_depth_15.rds"))
