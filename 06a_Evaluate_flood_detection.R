library(tidyverse)
library(PresenceAbsence)
#install.packages('ROCR')
#install.packages("C:/Users/mefen/Downloads/mccf1_1.1.tar.gz", repos = NULL, type = "source")
library(mccf1)
library(ggpubr)
library(patchwork)


## 1. Set up ------------------
Dir<-"D:/Dissertation/02_ch_flood_risk_detection/"

# Load model outputs
contrib.perSat<-readRDS(paste0(Dir,"Derived Data/Flood_occurrence_depth_model_outputs/var_contrib_per_source_occur_15.rds"))
fit_vs_var.perSat<-readRDS(paste0(Dir,"Derived Data/Flood_occurrence_depth_model_outputs/partial_dep_per_source_occur_15.rds"))
d.brt.perSat<-readRDS(paste0(Dir,"Derived Data/Flood_occurrence_depth_model_outputs/fit_vs_obs_per_source_occur_15.rds"))

#number of folds
k<-10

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


sat_names<-c("hls","sent","pal","station","hls","sent","pal","station")
eval.tab_list<-list()
pcc_logger_all_sum<-list()
pcc_depth_plots<-list()
var_imp_plots<-list()
plot_caps<-c("Optical imagery (model 3)","C-band SAR (model 4)","L-band SAR (model 5)","Tide stations (model 2)","Optical imagery (model 3)","C-band SAR (model 4)","L-band SAR (model 5)","Tide stations (model 2)")
pd_plot<-list()

#prevalence of flooding in each dataset (for calculating brier score)
prev<-c(0.5,0.5,0.5,0.5,0.5,0.5,0.5,0.5)

## 2. Get accuracy of satellite indicators ---------------------
# for each set of independent variables
for(s in 1:length(d.brt.perSat)){
  dat<-d.brt.perSat[[s]]

  # get the overall accuracy and accuracy by flood depth * veg type 
  
  #objects to hold outputs from all folds
  pcc_depth<-list()
  pcc_logger<-list()
  brier<-list() # brier (accuracy of probabilities)
  auc<-list() #AUC is a continuous measure of discrimination (0.8-1.0 is really good)
  tss<-list() # True SKill Statistic is a binary measure of discrimination
  sen<-list() #sensitivity (omission error)
  spec<-list() #specificity (commission error)
  pcc<-list() # percent correctly classified (overall accuracy)
  thres<-list() #use a threshold  that maximizes PCC (overall Accuracy)
  
  #for each fold
  for(i in 1:k){
    
    # Get continuous and binary accuracy metrics 
    
    # get threshold for binary classification based on MCC-F1 curve 
    # (less sensitive to unbalanced data which can inflate performance base on common class [Cao, Chicco, and Hoffman 2020])
    #for some of the folds in PALSAR, all the predictions are the same and this fails- check
    if(!all(dat[[i]]$pred==max(dat[[i]]$pred))&!all(as.numeric(as.character(dat[[i]]$obs))==max(as.numeric(as.character(dat[[i]]$obs))))){
      thr<- mccf1(
        # observed detection/non-detection
        response = dat[[i]]$obs,
        # predicted encounter rate from random forest
        predictor = dat[[i]]$pred)
      # identify best threshold
      thr<- summary(thr)$best_threshold[1]
    }else{
      thr<- max(dat[[i]]$pred)
    }
    
    # get PCC by surf depth and NDVI
    pcc_depth[[i]]<-dat[[i]]%>%
      mutate(
        NDVI_25=round(round(NDVI / 0.25) * 0.25, 1),
        NDVI_binary=ifelse(NDVI>=0.4,"Dense vegetation","Sparse vegetation/Open water"),
        NDVI_binary=factor(NDVI_binary,levels=c("Sparse vegetation/Open water","Dense vegetation")),
        pred=ifelse(pred>thr,1,0),
        CC=ifelse(pred==obs,1,0))%>%
      group_by(depth_5cm,NDVI_binary)%>%
      summarise(PCC=mean(CC)*100,
                n=n())%>%
      ungroup()%>%
      mutate(fold=i)
    
    # get PCC by logger
    pcc_logger[[i]]<-dat[[i]]%>%
      mutate(
        pred=ifelse(pred>thr,1,0),
        CC=ifelse(pred==obs,1,0))%>%
      group_by(logger)%>%
      summarise(PCC=mean(CC)*100,
                n=n())%>%
      ungroup()%>%
      mutate(fold=i)
    
    # overall accuracy metric tables
    accu_dat<-dat[[i]]%>%
      mutate(obs=as.numeric(as.character(obs)))%>%
      dplyr::select(logger,obs,pred)
    
    accu<-presence.absence.accuracy(accu_dat,threshold = thr)
    accu[, -c(1, 2)] <- signif(accu[, -c(1, 2)], digits = 3)
    
    
    # Then calculate the mean and SD of each metric across folds 
    # for brier, first calculate the score
    brier[[i]]<-round(as.numeric(dat[[i]]%>% 
      mutate(brier=(pred-obs)^2)%>%
      summarise(brier=sum(brier)/n())),3)
    # then make relative between datasets by making score relative to prevalence of outcome in the data
    # should now be 0-1 with 1 being perfect and 0 being no better than assigning all the average chance of flooding https://casrai.org/guides/brier-score
    brier[[i]]<-(1-(brier[[i]]/(prev[s]*(1-prev[s])))) 
    auc[[i]]<-accu[,"AUC"]
    tss[[i]]<-accu[,"sensitivity"]+accu[,"specificity"]-1
    sen[[i]]<-accu[,"sensitivity"]
    spec[[i]]<-accu[,"specificity"]
    pcc[[i]]<-accu[,"PCC"]
    thres[[i]]<-accu[,"threshold"]
  }
  
  
  # get PCC by logger
  pcc_logger_all<-do.call('rbind',pcc_logger)
  pcc_logger_all_sum[[s]]<-pcc_logger_all%>%
    group_by(logger)%>%
    summarise(mean_PCC=mean(PCC),
              CI_PCC=1.96*(sd(PCC)/length(PCC)),
              n=sum(n))
  
  
  #plot PCC by depth
  pcc_depth_all<-do.call('rbind',pcc_depth)
  pcc_depth_all_sum<-pcc_depth_all%>%
    group_by(depth_5cm,NDVI_binary)%>%
    summarise(mean_PCC=mean(PCC),
              CI_PCC=1.96*(sd(PCC)/length(PCC)),
              n=sum(n))%>%
    filter(!is.na(NDVI_binary))
  
  
  # if(s>=5){
  #    write.csv(pcc_depth_all_sum,paste0(Dir,"Derived Data/Tables/",sat_names[s],"_depthxNDVI_PCC_baseline.csv"), row.names = F)
  #  }else{
  #    write.csv(pcc_depth_all_sum,paste0(Dir,"Derived Data/Tables/",sat_names[s],"_depthxNDVI_PCC.csv"), row.names = F)
  #  }
  # 
  
  max_mean <- max(pcc_depth_all_sum$mean_PCC, na.rm = TRUE)
  max_n    <- max(pcc_depth_all_sum$n, na.rm = TRUE)
  
  rmse_depth_plots[[s]]<- local({
    
    # Capture the values for this iteration
    max_mean <- max_mean
    max_n <- max_n
  
  ggplot(pcc_depth_all_sum,aes(x=depth_5cm))+
    geom_col(aes(y = n /max_n * max_mean), 
             fill = "grey85", alpha = 0.6) +
    geom_point(aes(y=mean_PCC),size=1.5)+
    geom_errorbar(
      aes(ymin=mean_PCC-CI_PCC, ymax=mean_PCC+CI_PCC),
      width=0.15,color="red"
    )+
    facet_wrap(~NDVI_binary) +
    scale_y_continuous(
      name = "Percent of floods correctly classified",
      limits = c(0,100),
      sec.axis = sec_axis(
        trans = ~ . * max_n / max_mean,
        name = "Total observations"
      )
    )+
    scale_x_continuous(
      limits=c(-10,100),
      breaks = seq(0,100,by=10),
      name = "Observed inundation depth (cm)"
    )+
    theme_classic(base_size=14)+
    theme(
      axis.title.y = element_text(size = 18),
      axis.title.x = element_text(size = 18),
      axis.text.x  = element_text(size = 14),
      axis.text.y  = element_text(size = 14),
      strip.text = element_text(size = 18)
    )
  })
  
  
  
  
  #make overall accuracy table
  eval.tab_list[[s]]<-data.frame(brier=mean(unlist(brier),na.rm=T),
                                 brier.ci=round(1.96*(sd(unlist(brier))/length(brier)),3),
                                 brier.cirange=paste0(round(mean(unlist(brier))+1.96*(sd(unlist(brier))/length(brier)),3),"-",round(mean(unlist(brier))-1.96*(sd(unlist(brier))/length(brier)),3)),
                                 auc=mean(unlist(auc),na.rm=T),
                                 auc.ci=round(1.96*(sd(unlist(auc))/length(auc)),3),
                                 auc.cirange=paste0(round(mean(unlist(auc))+1.96*(sd(unlist(auc))/length(auc)),3),"-",round(mean(unlist(auc))-1.96*(sd(unlist(auc))/length(auc)),3)),
                                 tss=mean(unlist(tss),na.rm=T),
                                 tss.ci=round(1.96*(sd(unlist(tss))/length(tss)),3),
                                 tss.cirange=paste0(round(mean(unlist(tss))+1.96*(sd(unlist(tss))/length(tss)),3),"-",round(mean(unlist(tss))-1.96*(sd(unlist(tss))/length(tss)),3)),
                                 sen=mean(unlist(sen),na.rm=T),
                                 sen.ci=round(1.96*(sd(unlist(sen))/length(sen)),3),
                                 sen.cirange=paste0(round(mean(unlist(sen))+1.96*(sd(unlist(sen))/length(sen)),3),"-",round(mean(unlist(sen))-1.96*(sd(unlist(sen))/length(sen)),3)),
                                 spec=mean(unlist(spec),na.rm=T),
                                 spec.ci=round(1.96*(sd(unlist(spec))/length(spec)),3),
                                 spec.cirange=paste0(round(mean(unlist(spec))+1.96*(sd(unlist(spec))/length(spec)),3),"-",round(mean(unlist(spec))-1.96*(sd(unlist(spec))/length(spec)),3)),
                                 pcc=mean(unlist(pcc),na.rm=T),
                                 pcc.ci=round(1.96*(sd(unlist(pcc))/length(pcc)),3),
                                 pcc.cirange=paste0(round(mean(unlist(pcc))+1.96*(sd(unlist(pcc))/length(pcc)),3),"-",round(mean(unlist(pcc))-1.96*(sd(unlist(pcc))/length(pcc)),3)),
                                 thresh=mean(unlist(thres),na.rm=T),
                                 thresh.ci=round(1.96*(sd(unlist(thres))/length(thres)),3),
                                 thresh.cirange=paste0(round(mean(unlist(thres))+1.96*(sd(unlist(thres))/length(thres)),3),"-",round(mean(unlist(thres))-1.96*(sd(unlist(thres))/length(thres)),3)))

 
}



# Test if satellites have better accuracy for logger locations where the station data did poorly
  # first get the loggers that had below mean accuracy for station predictions
station_results<-pcc_logger_all_sum[[4]]%>%
  filter(mean_PCC<=mean(mean_PCC))%>%
  mutate(data_type="Tide stations")
  # then get the performance for these loggers in the satellite predictions
hls_results<-pcc_logger_all_sum[[1]]%>%
  filter(logger%in%station_results$logger)%>%
  mutate(data_type="Optical imagery")

sentinel_results<-pcc_logger_all_sum[[2]]%>%
  filter(logger%in%station_results$logger)%>%
  mutate(data_type="C-band SAR imagery")

pal_results<-pcc_logger_all_sum[[3]]%>%
  filter(logger%in%station_results$logger)%>%
  mutate(data_type="L-band SAR imagery")

all_results<-do.call("rbind",list(station_results,hls_results,sentinel_results,pal_results))

ggplot(all_results,aes(x=logger))+
  geom_point(aes(y=mean_PCC,color=data_type),size=1.5)+
  geom_errorbar(
    aes(ymin=pmax(mean_PCC-CI_PCC,0), ymax=pmin(mean_PCC+CI_PCC,1), color=data_type),
    width=0.15
  )+
  scale_color_manual(values=c("#000000","#009292","#B66DFF","#DB6D00"),
                     limits=c("Tide stations","Optical imagery","C-band SAR imagery","L-band SAR imagery"))+
  scale_y_continuous(
    name = "Mean percent of floods correctly classified ± 95% CI",
    limits = c(0,1)
  )+
  labs(color="Data source",x="Logger ID")+
  theme_bw(base_size=14)+
  theme(
    axis.title.y = element_text(size = 18),
    axis.title.x = element_text(size = 18),
    axis.text.y  = element_text(size = 14),
    axis.text.x = element_text(size = 14,angle = 45, hjust = 1)
  )

ggsave(paste0(Dir,"Figures/PCC_by_loggers_source_compare.png"),
       width=10,height=6,dpi=300,units = "in")




## 3. Plot variable importance -------------
# for each set of independent variables
for(s in 1:length(contrib.perSat)){
  # combine var importance across folds into one table 
  var_p <- reduce(contrib.perSat[[s]], ~ left_join(.x, .y, by = "var"))%>%
    pivot_longer(cols = -1,names_to = "fold",values_to = "importance")%>%
    mutate(type=case_when(
      var%in%c(aux_vars)~"Baseline variable",
      TRUE~"Data source variable"
    ),
    var=gsub("`","",var),
    importance=round(importance,2)
    )
  
  if(s==1){
    var_p$var<-recode_factor(as.factor(var_p$var),"elevation_mllw_15"="Elevation (MLLW)",
                             "FLATS_plus"="FLATS", 
                             "NDWIxu"="Xu NDWI",
                             "NDWImcf"="McFeeters NDWI",
                             "TCWet"="Tasseled cap wetness",
                             "WIfisher"="Fisher water index", 
                             "RED"="Red SR",
                             "GREEN"="Green SR",
                             "BLUE"="Blue SR",
                             "NIR"="NIR SR",
                             "SWIR1"="SWIR1 SR",
                             "SWIR2"="SWIR2 SR",
                             "redgreen_ratio"="Red green ratio", 
                             "NDVI"="Mean monthly NDVI", 
                             "doy"="Day of year",
                             "year"="Year",
                             "time_since_moon"="Days since full/new moon",
                             'lat'='Latitude')
  }
  if(s==2){
    var_p$var<-recode_factor(as.factor(var_p$var),"elevation_mllw_15"="Elevation (MLLW)",
                             "VV_smoothed50"="VV backscatter", 
                             "VH_smoothed50"="VH backscatter",
                             "VV_VH_smoothed50"="VV/VH ratio",
                             "angle"="View angle",
                             "NDVI"="Mean monthly NDVI", 
                             "doy"="Day of year",
                             "year"="Year",
                             "time_since_moon"="Days since full/new moon",
                             'lat'='Latitude')
  }
  if(s==3){
    var_p$var<-recode_factor(as.factor(var_p$var),"elevation_mllw_15"="Elevation (MLLW)",
                             "HH"="HH backscatter", 
                             "HV"="HV backscatter",
                             "HH_HV"="HH/HV ratio",
                             "NDVI"="Mean monthly NDVI", 
                             "doy"="Day of year",
                             "year"="Year",
                             "time_since_moon"="Days since full/new moon",
                             'lat'='Latitude')
  }
  if(s==4){
    var_p$var<-recode_factor(as.factor(var_p$var),"elevation_mllw_15"="Elevation (MLLW)",
                             "surf_depth_noaa_15"="Tide level", 
                             "NDVI"="Mean monthly NDVI", 
                             "doy"="Day of year",
                             "year"="Year",
                             "time_since_moon"="Days since full/new moon",
                             'lat'='Latitude')
  }
  
  if(s%in%c(5:8)){
    var_p$var<-recode_factor(as.factor(var_p$var),"elevation_mllw_15"="Elevation (MLLW)",
                             "doy"="Day of year",
                             "year"="Year",
                             "time_since_moon"="Days since full/new moon",
                             'lat'='Latitude')
  }
  
  # compute ordering from most to least important vars
  order_df <- var_p %>%
    group_by(var) %>%
    summarise(mean_imp = mean(importance, na.rm = TRUE)) %>%
    arrange(desc(mean_imp))
  
  # apply factor levels
  var_p <- var_p %>%
    mutate(var = factor(var, levels = order_df$var))
  

  if(s%in%c(1:4)){
    var_imp_plots[[s]]<-ggerrorplot(var_p, x = "var", y = "importance", 
                                    desc_stat = "mean_sd", 
                                    color = "type",
                                    palette=c("black","red"),
                                    add = "jitter", 
                                    error.plot="pointrange",
                                    add.params = list(alpha=0.3)
    )+
      coord_flip()+
      geom_hline(yintercept = 0,linetype = "dashed")+
      labs(y="Change in OOB error (Brier score)",x="",color="")+
      ylim(c(-0.05,0.4))+
      theme_bw(base_size=14)+
      theme(
        axis.title.y = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14),
        legend.text = element_text(size=14)
      )
    
  }else{
    var_imp_plots[[s]]<-ggerrorplot(var_p, x = "var", y = "importance", 
                                    desc_stat = "mean_sd", 
                                    color = "type",
                                    palette=c("black"),
                                    add = "jitter", 
                                    error.plot="pointrange",
                                    add.params = list(alpha=0.3)
    )+
      coord_flip()+
      geom_hline(yintercept = 0,linetype = "dashed")+
      labs(y="Change in OOB error (Brier score)",x="",color="")+
      ylim(c(-0.05,0.4))+
      theme_bw(base_size=14)+
      theme(
        axis.title.y = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14),
        legend.text = element_text(size=14)
      )
  }
  


  
  
## 3. Plot partial dependence for important variables -------------

  # take all the predicted values per variable for each fold and get confidence intervals
  fit_vs_var_all <- do.call('rbind',fit_vs_var.perSat[[s]])%>%
    group_by(var,fold)%>%
    arrange(x)%>%
    mutate(x_break=row_number())%>%
    ungroup()
  
  fit_vs_var_all2 <- group_by(fit_vs_var_all,
                              var,x_break)%>%
    summarise(y_mean=mean(y),
              y_ci=(sd(y)/sqrt(n()))*1.959964,
              x_mean=mean(x))%>%
    ungroup()
  
  if(s==1){
    fit_vs_var_all2$var<-recode_factor(as.factor(fit_vs_var_all2$var),"elevation_mllw_15"="Elevation (MLLW)",
                             "FLATS_plus"="FLATS", 
                             "NDWIxu"="Xu NDWI",
                             "NDWImcf"="McFeeters NDWI",
                             "TCWet"="Tasseled cap wetness",
                             "WIfisher"="Fisher water index", 
                             "RED"="Red SR",
                             "GREEN"="Green SR",
                             "BLUE"="Blue SR",
                             "NIR"="NIR SR",
                             "SWIR1"="SWIR1 SR",
                             "SWIR2"="SWIR2 SR",
                             "redgreen_ratio"="Red green ratio", 
                             "NDVI"="Mean monthly NDVI", 
                             "doy"="Day of year",
                             "year"="Year",
                             "time_since_moon"="Days since full/new moon",
                             'lat'='Latitude')
  }
  if(s==2){
    fit_vs_var_all2$var<-recode_factor(as.factor(fit_vs_var_all2$var),"elevation_mllw_15"="Elevation (MLLW)",
                             "VV_smoothed50"="VV backscatter", 
                             "VH_smoothed50"="VH backscatter",
                             "VV_VH_smoothed50"="VV/VH ratio",
                             "angle"="View angle",
                             "NDVI"="Mean monthly NDVI", 
                             "doy"="Day of year",
                             "year"="Year",
                             "time_since_moon"="Days since full/new moon",
                             'lat'='Latitude')
  }
  if(s==3){
    fit_vs_var_all2$var<-recode_factor(as.factor(fit_vs_var_all2$var),"elevation_mllw_15"="Elevation (MLLW)",
                             "HH"="HH backscatter", 
                             "HV"="HV backscatter",
                             "HH_HV"="HH/HV ratio",
                             "NDVI"="Mean monthly NDVI", 
                             "doy"="Day of year",
                             "year"="Year",
                             "time_since_moon"="Days since full/new moon",
                             'lat'='Latitude')
  }
  if(s==4){
    fit_vs_var_all2$var<-recode_factor(as.factor(fit_vs_var_all2$var),"elevation_mllw_15"="Elevation (MLLW)",
                             "surf_depth_noaa_15"="Tide level", 
                             "NDVI"="Mean monthly NDVI", 
                             "doy"="Day of year",
                             "year"="Year",
                             "time_since_moon"="Days since full/new moon",
                             'lat'='Latitude')
  }
  
  if(s%in%c(5:8)){
    fit_vs_var_all2$var<-recode_factor(as.factor(fit_vs_var_all2$var),"elevation_mllw_15"="Elevation (MLLW)",
                             "doy"="Day of year",
                             "year"="Year",
                             "time_since_moon"="Days since full/new moon",
                             'lat'='Latitude')
  }
  
  plot_vars<-head(order_df$var,n=3)
  # now plot the relationships for the most important predictors (partial dep plots)
  if(all(c("Latitude","Elevation (MLLW)")%in%plot_vars)){
  p1<-ggplot(fit_vs_var_all2%>%filter(var=="Latitude"), aes(x = x_mean, y = y_mean)) +
    geom_line(linewidth = 1) +
    geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
    ggtitle(plot_caps[s])+
    labs(y="",x="Latitude")+
    ylim(c(0,1))+
    theme_classic(base_size=14)+
    theme(
      axis.title.y = element_text(size = 18),
      axis.title.x = element_text(size = 18),
      axis.text.x  = element_text(size = 14),
      axis.text.y  = element_text(size = 14)
    )
  p2<-ggplot(fit_vs_var_all2%>%filter(var=="Elevation (MLLW)"), aes(x = x_mean, y = y_mean)) +
    geom_line(linewidth = 1) +
    geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
    ylim(c(0,1))+
    theme_classic(base_size=14)+
    theme(
      axis.title.y = element_text(size = 18),
      axis.title.x = element_text(size = 18),
      axis.text.x  = element_text(size = 14),
      axis.text.y  = element_text(size = 14)
    )+
    labs(x="Elevation (meters from MLLW)")
  if(s%in%c(1,5)){
    p2<-p2+
      labs(y="Probability of inundation at logger",x="Elevation (meters from MLLW)")
  }else{
    p2<-p2+
      labs(x="Elevation (meters from MLLW)")+
      theme(axis.title.y = element_blank())
  }
  p3<-ggplot(fit_vs_var_all2%>%filter(var==plot_vars[3]), aes(x = x_mean, y = y_mean)) +
    geom_line(linewidth = 1) +
    geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
    labs(y="",x=plot_vars[3])+
    ylim(c(0,1)) +
    theme_classic(base_size=14)+
    theme(
      axis.title.y = element_text(size = 18),
      axis.title.x = element_text(size = 18),
      axis.text.x  = element_text(size = 14),
      axis.text.y  = element_text(size = 14)
    )
 
  }
  
  
  
  if(all(!c("Elevation (MLLW)")%in%plot_vars)){
    p1<-ggplot(fit_vs_var_all2%>%filter(var==plot_vars[1]), aes(x = x_mean, y = y_mean)) +
      geom_line(linewidth = 1) +
      geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
      ggtitle(plot_caps[s])+
      labs(y="",x=plot_vars[1])+
      ylim(c(0,1))+
      theme_classic(base_size=14)+
      theme(
        axis.title.y = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14)
      )
    p2<-ggplot(fit_vs_var_all2%>%filter(var==plot_vars[2]), aes(x = x_mean, y = y_mean)) +
      geom_line(linewidth = 1) +
      geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
      ylim(c(0,1))+
      theme_classic(base_size=14)+
      theme(
        axis.title.y = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14)
      )
    if(s%in%c(1,5)){
      p2<-p2+
        labs(y="Probability of inundation at logger",x=plot_vars[2])
    }else{
      p2<-p2+
        labs(x=plot_vars[2])+
        theme(axis.title.y = element_blank())
    }
    p3<-ggplot(fit_vs_var_all2%>%filter(var==plot_vars[3]), aes(x = x_mean, y = y_mean)) +
      geom_line(linewidth = 1) +
      geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
      labs(y="",x=plot_vars[3])+
      ylim(c(0,1)) +
      theme_classic(base_size=14)+
      theme(
        axis.title.y = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14)
      )
    
  }
  
#use this code to get the top vars first
    # p1<-ggplot(fit_vs_var_all2%>%filter(var==plot_vars[1]), aes(x = x_mean, y = y_mean)) +
    #   geom_line(linewidth = 1) +
    #   geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
    #   ggtitle(plot_caps[s])+
    #   labs(y="",x=plot_vars[1])+
    #   ylim(c(0,1))+
    #   theme_bw(base_size=14)+
    #   theme(
    #     axis.title.y = element_text(size = 18),
    #     axis.title.x = element_text(size = 18),
    #     axis.text.x  = element_text(size = 14),
    #     axis.text.y  = element_text(size = 14)
    #   )
    # p2<-ggplot(fit_vs_var_all2%>%filter(var==plot_vars[2]), aes(x = x_mean, y = y_mean)) +
    #   geom_line(linewidth = 1) +
    #   geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
    #   ylim(c(0,1))+
    #   theme_bw(base_size=14)+
    #   theme(
    #     axis.title.y = element_text(size = 18),
    #     axis.title.x = element_text(size = 18),
    #     axis.text.x  = element_text(size = 14),
    #     axis.text.y  = element_text(size = 14)
    #   )
    # if(s%in%c(1,5)){
    #   p2<-p2+
    #     labs(y="Probability of inundation at logger",x=plot_vars[2])
    # }else{
    #   p2<-p2+
    #     labs(x=plot_vars[2])+
    #     theme(axis.title.y = element_blank())
    # }
    # p3<-ggplot(fit_vs_var_all2%>%filter(var==plot_vars[3]), aes(x = x_mean, y = y_mean)) +
    #   geom_line(linewidth = 1) +
    #   geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
    #   labs(y="",x=plot_vars[3])+
    #   ylim(c(0,1)) +
    #   theme_bw(base_size=14)+
    #   theme(
    #     axis.title.y = element_text(size = 18),
    #     axis.title.x = element_text(size = 18),
    #     axis.text.x  = element_text(size = 14),
    #     axis.text.y  = element_text(size = 14)
    #   )
    # 
  


pd_plot[[s]]<-(p1/p2/p3+plot_layout(axes = "collect"))

}




## 4. write plots and tables with all datasets combined --------------------------

# model performance table
eval.tab_list2<-purrr::map2(
  eval.tab_list,c("Full model", "Full model", "Full model", "Full model", 
                  "Baseline model", "Baseline model","Baseline model","Baseline model"),
  ~ mutate(.x, Model = .y)
)
eval.tab_list3<-purrr::map2(
  eval.tab_list2,c("Optical", 
                  "C-band SAR", 
                  "L-band SAR", 
                  "Tide station",
                  "Optical", 
                  "C-band SAR", 
                  "L-band SAR", 
                  "Tide station"),
  ~ mutate(.x, Data_source = .y)
)

eval.tab<-do.call('rbind',eval.tab_list3)%>%
  arrange(Data_source,desc(auc))

eval.tab2<-eval.tab%>%
  group_by(Data_source)%>%
  mutate(
    across(
      c(brier,auc,tss,sen,spec,pcc),
      ~ round((.x - .x[Model=="Baseline model"])/.x[Model=="Baseline model"],2),
      .names = "diff_{.col}"
    )
  )
  

write.csv(eval.tab2,paste0(Dir,"Derived Data/Tables/flood_detection_evaluation_15.csv"), row.names = F)


# make plot showing difference between baseline and complex model for each data source
plot1<-ggplot(eval.tab%>%filter(Data_source=="Optical"),aes(x=Model))+
  geom_point(aes(y=pcc),size=3)+
  geom_errorbar(
    aes(ymin=pcc-pcc.ci, ymax=pcc+pcc.ci),
    width=0.15,color="red"
  )+
  scale_y_continuous(
    name = "Mean percent of floods correctly classified ± 95% CI",
    limits = c(0.75,1)
    )+
  labs(title="Optical",x=NULL)+
  theme_classic(base_size = 14)+
  theme(
    axis.title.y = element_text(size = 18),
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )

plot2<-ggplot(eval.tab%>%filter(Data_source=="C-band SAR"),aes(x=Model))+
  geom_point(aes(y=pcc),size=3)+
  geom_errorbar(
    aes(ymin=pcc-pcc.ci, ymax=pcc+pcc.ci),
    width=0.15,color="red"
  )+
  scale_y_continuous(
    name = "Mean percent of floods correctly classified ± 95% CI",
    limits = c(0.75,1)
  )+
  labs(title="C-band SAR",x=NULL)+
  theme_classic(base_size = 14)+
  theme(
    axis.title.y = element_text(size = 18),
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )

plot3<-ggplot(eval.tab%>%filter(Data_source=="L-band SAR"),aes(x=Model))+
  geom_point(aes(y=pcc),size=3)+
  geom_errorbar(
    aes(ymin=pcc-pcc.ci, ymax=pcc+pcc.ci),
    width=0.15,color="red"
  )+
  scale_y_continuous(
    name = "Mean percent of floods correctly classified ± 95% CI",
    limits = c(0.75,1)
  )+
  labs(title="L-band SAR",x=NULL)+
  theme_classic(base_size = 14)+
  theme(
    axis.title.y = element_text(size = 18),
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )

plot4<-ggplot(eval.tab%>%filter(Data_source=="Tide station"),aes(x=Model))+
  geom_point(aes(y=pcc),size=3)+
  geom_errorbar(
    aes(ymin=pcc-pcc.ci, ymax=pcc+pcc.ci),
    width=0.15,color="red"
  )+
  scale_y_continuous(
    name = "Mean percent of floods correctly classified ± 95% CI",
    limits = c(0.75,1)
  )+
  labs(title="Tide stations",x=NULL)+
  theme_classic(base_size = 14)+
  theme(
    axis.title.y = element_text(size = 18),
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )

(plot1/plot2/plot3/plot4)+plot_layout(guides="collect",axis_titles = "collect")
ggsave(paste0(Dir,"Figures/model_perform_comparison_occur_15.png"),
       width=4,height=10,dpi=300,units = "in")


#depth x veg plots
((rmse_depth_plots[[1]]+theme(axis.title.x = element_blank(),axis.title.y = element_blank()))/(rmse_depth_plots[[2]]+theme(axis.title.x=element_blank()))/(rmse_depth_plots[[3]]+theme(axis.title.y=element_blank())))+
  plot_annotation(tag_levels = "A")&
  theme(plot.tag=element_text(size=18,face="bold",margin=margin(r=10)))
ggsave(paste0(Dir,"Figures/all_PCC_by_depthxNDVI_15.png"),
       width=10,height=16,dpi=300,units = "in")


# variable importance plot for all satellite indicators
((var_imp_plots[[1]]+labs(title="Optical imagery (model 3)"))/(var_imp_plots[[2]]+labs(title="C-band SAR (model 4)"))/(var_imp_plots[[3]]+labs(title="L-band SAR (model 5)"))/(var_imp_plots[[4]]+ theme(legend.position = "none")+labs(title="Tide stations (model 2)")))+plot_layout(guides="collect",axis_titles = "collect")
ggsave(paste0(Dir,"Figures/var_importance_flood_detection_15.png"),
       width=10,height=16,dpi=300,units = "in")
(var_imp_plots[[5]]/var_imp_plots[[6]]/var_imp_plots[[7]]/(var_imp_plots[[8]]+ theme(legend.position = "none")))+plot_annotation(tag_levels = "A")+plot_layout(guides="collect",axis_titles = "collect")
ggsave(paste0(Dir,"Figures/var_importance_flood_detection_baseline_15.png"),
       width=10,height=16,dpi=300,units = "in")




# Combined partial dependence plots
(pd_plot[[1]]|pd_plot[[2]]|pd_plot[[3]]|pd_plot[[4]])&
  theme(plot.title = element_text(hjust = 0.5, face = "bold",size=20))
ggsave(paste0(Dir,"Figures/partial_dep_flood_detection_15.png"),
       width=18,height=13,dpi=400,units = "in")

(pd_plot[[5]]|pd_plot[[6]]|pd_plot[[7]]|pd_plot[[8]])&
  theme(plot.title = element_text(hjust = 0.5, face = "bold",size=20))
ggsave(paste0(Dir,"Figures/partial_dep_flood_detection_baseline_15.png"),
       width=18,height=13,dpi=400,units = "in")



# making combined plots across presence and depth
var_imp_plot_presence<-((var_imp_plots[[1]]+theme(legend.position = "none")+labs(title="Optical imagery"))/(var_imp_plots[[2]]+theme(legend.position = "none")+labs(title="C-band SAR"))/(var_imp_plots[[3]]+theme(legend.position = "none")+labs(title="L-band SAR"))/(var_imp_plots[[4]]+ theme(legend.position = "none")+labs(title="Tide stations")))+plot_layout(axis_titles = "collect", heights=c(1,0.8,0.8,0.6))


part_dep_presence<-pd_plot[[4]]
part_dep_presence[[1]]<-part_dep_presence[[1]]+
  theme(title = element_blank())
part_dep_presence[[2]]<-part_dep_presence[[2]]+
  labs(y="Prorbability of inundation")+
  theme(axis.title.y = element_text(angle=90,size=18,margin=margin(r=10)))


