library(tidyverse)
library(data.table)
library(ranger)
library(tuneRanger)

Dir<-"D:/Dissertation/02_ch_flood_risk_detection/"

## 1. Read in files ---------------------- *** redo flooding freq at a 5m resolution
# Monthly flood patterns at loggers
monthly_flood_dat<-read.csv(paste0(Dir,"Derived Data/04_logger_evaluation_datasets/logger_monthly_flood_freq_5.csv"))%>%
  mutate(date=dmy(paste0("01/",gsub("_","/",month_year))),
         month=month(date),
         year=year(date))


# Global wetland watch flooding freq
gww<-read.csv(paste0(Dir,"Data/Environmental_Covariates/GWW/tideFreq_all_loggers_5mbuff.csv"))%>%
  dplyr::select(site,logger,period,flood_freq_gww=intertidal_mean,image_n=imageCount_max)%>%
  #assign each 3 year period to the middle year
  mutate(period=case_when(
    period=="17_19"~2018,
    period=="20_22"~2021,
    period=="23_25"~2024
  ))


# Naip PCs
naip<-map(unlist(map(paste0(Dir,"Data/Environmental_Covariates/NAIP/"),~list.files(.,pattern = ".csv$",full.names=T))),read.csv)
naip<-map2(naip,c(2018,2021,2024),function(x,y){
  x%>%
    dplyr::select(site,logger,pc3=pc3_mean, pc2=pc2_mean,pc1=pc1_mean)%>%
    mutate(period=y)
})
naip<-do.call('rbind',naip)


# function to calculate partial dependence for a single predictor
source("C:/Users/mefen/OneDrive/Documents/Github/UConn_Dissertation/CH2_RS_Flood_Detection/Functions/Calculate.Partial.Dep.R")




## 2. Compile independent and dependent vars  -----------------------
gww_rf_dat<-gww%>%
  mutate(start_dt=mdy(paste0("01/01/",period-1)),
         end_dt=mdy(paste0("01/01/",period+1)))%>%
  right_join(monthly_flood_dat,
             by = join_by(
               site, logger, start_dt <= date, end_dt >= date)
  )%>%
  dplyr::select(flood_freq,max_depth,flood_freq_gww,elevation_mllw_5,logger,year,month,lat)%>%
  filter(!is.na(flood_freq_gww))%>%
  distinct(.keep_all = T)

naip_rf_dat<-naip%>%
  mutate(start_dt=mdy(paste0("01/01/",period-1)),
         end_dt=mdy(paste0("01/01/",period+1)))%>%
  right_join(monthly_flood_dat%>%
               mutate(date=dmy(paste0("01/",gsub("_","/",month_year))),
                      month=month(date)),
             by = join_by(
               site, logger, start_dt <= date, end_dt >= date)
  )%>%
  filter(!is.na(pc3))%>%
  dplyr::select(flood_freq,max_depth,pc1,pc2,pc3,elevation_mllw_5,logger,year,month,lat)%>%
  distinct(.keep_all = T)





## 3. Divide into testing and training data -----------------------
set.seed(123)
k<-10 # number of partitions to make (10 comes to 10% withheld for validation)
# select from each flood class to maintain prevalence of the classes in each group
gww_rf_dat<- gww_rf_dat%>%
  mutate(group = sample(rep(1:k, length.out = n()))) #rep assigns each row to a group, sample shuffles the group numbers
naip_rf_dat <- naip_rf_dat%>%  
  mutate(group = sample(rep(1:k, length.out = n()))) 


#make a third dataset without flood product variables
base_rf_dat<-gww_rf_dat%>%
  dplyr::select(-flood_freq_gww)


## 4. Build models ----------------------
dat_brt_list<-list(gww_rf_dat,naip_rf_dat,base_rf_dat)
contrib.perProd.freq<-list() #variable contribution
contrib.perProd.depth<-list() #variable contribution
fit_vs_var.perProd.freq<-list() #fitted values vs predictor
fit_vs_var.perProd.depth<-list() #fitted values vs predictor
d.brt.perProd.freq<-list() #true and predicted flooding
d.brt.perProd.depth<-list() #true and predicted flooding

# for each data product
for (s in 1:length(dat_brt_list)){
  dat_brt<-dat_brt_list[[s]]
  
  # Objects to hold BRT outputs for each fold
  contrib_freq<-list() #variable contribution
  contrib_depth<-list() #variable contribution
  pd_list_freq<-list() #fitted values vs predictor
  pd_list_depth<-list() #fitted values vs predictor
  d.brt_freq<-list() #true and predicted flooding
  d.brt_depth<-list() #true and predicted flooding
  
  
# and then for each fold
for(i in 1:k){

  # divide into testing and training 
  dat_train<-dat_brt[dat_brt$group!=i,]%>%dplyr::select(-group,-logger)
  dat_test<-dat_brt[dat_brt$group==i,]%>%dplyr::select(-group,-logger)
  
  # build flooding freq models and predict
set.seed(123)
res <- as.data.frame(tuneMtryFast(flood_freq ~ ., 
                                  data=dat_train%>%
                                    dplyr::select(-max_depth), 
                                  stepFactor = 1.5))%>%
  arrange(OOBError)
set.seed(123)
rf_freq<-ranger(formula =  flood_freq ~ ., 
           data=dat_train%>%
             dplyr::select(-max_depth),
           importance = "permutation",
           probability = FALSE,
           replace = TRUE, 
           mtry=res$mtry[1])# number of variables to select for each tree


  # build max depth models and predict
set.seed(123)
res <- as.data.frame(tuneMtryFast(max_depth ~ ., 
                                  data = dat_train%>%
                                    dplyr::select(-flood_freq),
                                  stepFactor = 1.5))%>%
  arrange(OOBError)
set.seed(123)
rf_depth<-ranger(formula =  max_depth ~ ., 
           data = dat_train%>%
             dplyr::select(-flood_freq),
           importance = "permutation",
           probability = FALSE,
           replace = TRUE, 
           mtry=res$mtry[1])# number of variables to select for each tree

#### 2d) Get variable importance ----
contrib_freq[[i]]<-data.frame(var=names(rf_freq$variable.importance), imp=rf_freq$variable.importance)
names(contrib_freq[[i]])<-c("var",paste0("F_",i))
rownames(contrib_freq[[i]])<-NULL

contrib_depth[[i]]<-data.frame(var=names(rf_depth$variable.importance), imp=rf_depth$variable.importance)
names(contrib_depth[[i]])<-c("var",paste0("F_",i))
rownames(contrib_depth[[i]])<-NULL



#### 2e) Get partial dependence of predictor vars ----
pd <- NULL
for (predictor in contrib_freq[[i]]$var) {
  pd <- Calculate.Partial.Dep(predictor, 
                              model = rf_freq,
                              data = dat_train)%>% 
    bind_rows(pd)
}
pd_list_freq[[i]]<-pd%>%
  mutate(fold=i)%>%
  rename(var=predictor,y=response)

pd <- NULL
for (predictor in contrib_depth[[i]]$var) {
  pd <- Calculate.Partial.Dep(predictor, 
                              model = rf_depth,
                              data = dat_train)%>% 
    bind_rows(pd)
}
pd_list_depth[[i]]<-pd%>%
  mutate(fold=i)%>%
  rename(var=predictor,y=response)


#### 2f) Predict to test data ----
# create df of test observations and predictions to evaluate model performance
preds<- NULL
preds <- predict(rf_freq, dat_test, type="response")[["predictions"]]
d.brt_freq[[i]] <- data.frame(logger=dat_brt[dat_brt$group==i,]$logger,
                         year=dat_brt[dat_brt$group==i,]$year,
                         month=dat_brt[dat_brt$group==i,]$month,
                         obs=dat_test$flood_freq, 
                         pred=preds)
preds <- NULL
preds <- predict(rf_depth, dat_test, type="response")[["predictions"]]
d.brt_depth[[i]] <- data.frame(logger=dat_brt[dat_brt$group==i,]$logger,
                              year=dat_brt[dat_brt$group==i,]$year,
                              month=dat_brt[dat_brt$group==i,]$month,
                              obs=dat_test$max_depth, 
                              pred=preds)

#Out-of-bag prediction error is calculated as accuracy (proportion of misclassified observations) for classification, 
# mean squared error (MSE) for regression 


#print progress
print(paste0("------------------- Product ",s," Loop ",i," of ",k, " ",(i/k)*100,"%-----------------------"))
}  #end loop through k-folds of the data
  
  ## 3. List results for each satellite --------------------
  contrib.perProd.freq[[s]]<-contrib_freq #variable contribution
  contrib.perProd.depth[[s]]<-contrib_depth #variable contribution
  fit_vs_var.perProd.freq[[s]]<-pd_list_freq #fitted values vs predictor
  fit_vs_var.perProd.depth[[s]]<-pd_list_depth #fitted values vs predictor
  d.brt.perProd.freq[[s]]<-d.brt_freq #true and predicted flooding
  d.brt.perProd.depth[[s]]<-d.brt_depth #true and predicted flooding
  
} #end loop through satellites  







## 6. evaluate RMSE and MAE of estimates using the different methods ----------
prod_names<-c("gww","naip","base")
eval.tab_list_freq<-list()
eval.tab_list_depth<-list()
var_imp_plots_freq<-list()
var_imp_plots_depth<-list()
plot_caps<-c("Global Wetland Watch","NAIP Principal Components","Baseline")
pd_plot_freq<-list()
pd_plot_depth<-list()



# Get accuracy of data products 
# for each set of independent variables
for(s in 1:length(d.brt.perProd.freq)){
    
  dat_freq<-d.brt.perProd.freq[[s]]
  dat_depth<-d.brt.perProd.depth[[s]]
  # get the overall accuracy 
  
    # objects to hold outputs from all folds
  rmse_freq<-list()
  mae_freq<-list()
  rmse_depth<-list()
  mae_depth<-list()
  
    # for each fold
  for(i in 1:k){
    
    # overall accuracy table (RSME- skewed by outliers, MAE- less sensitive to large errors)
    accu_freq<-dat_freq[[i]]%>%
      summarise(RMSE=round(caret::RMSE(pred=(pred),obs=(obs))),
                MAE=round(mean(abs((obs)-(pred)))),
                n=n())%>%
      mutate(fold=i)
    
    # Then calculate the mean and SD of each metric across folds for each modeling method
    rmse_freq[[i]]<-accu_freq[,"RMSE"]
    mae_freq[[i]]<-accu_freq[,"MAE"]
    
    accu_depth<-dat_depth[[i]]%>%
      summarise(RMSE=round(caret::RMSE(pred=(pred),obs=(obs))),
                MAE=round(mean(abs((obs)-(pred)))),
                n=n())%>%
      mutate(fold=i)
    
    # Then calculate the mean and SD of each metric across folds for each modeling method
    rmse_depth[[i]]<-accu_depth[,"RMSE"]
    mae_depth[[i]]<-accu_depth[,"MAE"]
  }
  
  
  
  #make overall accuracy table
  eval.tab_list_freq[[s]]<-data.frame(rmse=mean(unlist(rmse_freq),na.rm=T),
                                 rmse.ci=round(1.96*(sd(unlist(rmse_freq))/length(rmse_freq)),3),
                                 rmse.cirange=paste0(round(mean(unlist(rmse_freq))+1.96*(sd(unlist(rmse_freq))/length(rmse_freq)),3),"-",round(mean(unlist(rmse_freq))-1.96*(sd(unlist(rmse_freq))/length(rmse_freq)),3)),
                                 mae=mean(unlist(mae_freq),na.rm=T),
                                 mae.ci=round(1.96*(sd(unlist(mae_freq))/length(mae_freq)),3),
                                 mae.cirange=paste0(round(mean(unlist(mae_freq))+1.96*(sd(unlist(mae_freq))/length(mae_freq)),3),"-",round(mean(unlist(mae_freq))-1.96*(sd(unlist(mae_freq))/length(mae_freq)),3)))
  eval.tab_list_depth[[s]]<-data.frame(rmse=mean(unlist(rmse_depth),na.rm=T),
                                      rmse.ci=round(1.96*(sd(unlist(rmse_depth))/length(rmse_depth)),3),
                                      rmse.cirange=paste0(round(mean(unlist(rmse_depth))+1.96*(sd(unlist(rmse_depth))/length(rmse_depth)),3),"-",round(mean(unlist(rmse_depth))-1.96*(sd(unlist(rmse_depth))/length(rmse_depth)),3)),
                                      mae=mean(unlist(mae_depth),na.rm=T),
                                      mae.ci=round(1.96*(sd(unlist(mae_depth))/length(mae_depth)),3),
                                      mae.cirange=paste0(round(mean(unlist(mae_depth))+1.96*(sd(unlist(mae_depth))/length(mae_depth)),3),"-",round(mean(unlist(mae_depth))-1.96*(sd(unlist(mae_depth))/length(mae_depth)),3)))
  
}







# Plot variable importance 
# for each set of independent variables
for(s in 1:length(contrib.perProd.freq)){ 
  # combine var importance across folds into one table 
  var_p <- reduce(contrib.perProd.freq[[s]], ~ left_join(.x, .y, by = "var"))%>%
    pivot_longer(cols = -1,names_to = "fold",values_to = "importance")%>%
    mutate(type=case_when(
      var%in%c("lat","elevation_mllw_5","month","year")~"Baseline variable",
      TRUE~"Imagery product variable"
    ),
    var=gsub("`","",var),
    importance=round(sqrt(abs(importance)),2)*sign(importance)
    )
  if(s==1){
    var_p$var<-recode_factor(as.factor(var_p$var),"elevation_mllw_5"="Elevation (MLLW)",
                             "flood_freq_gww"="GWW flooding frequency", 
                             "month"="Month",
                             "year"="Year",
                             'lat'='Latitude')
  }
  if(s==2){
    var_p$var<-recode_factor(as.factor(var_p$var),"elevation_mllw_5"="Elevation (MLLW)",
                             "pc1"="Principal component 1", 
                             "pc2"="Principal component 2", 
                             "pc3"="Principal component 3", 
                             "month"="Month",
                             "year"="Year",
                             'lat'='Latitude')
  }
  if(s==3){
    var_p$var<-recode_factor(as.factor(var_p$var),"elevation_mllw_5"="Elevation (MLLW)",
                             "month"="Month",
                             "year"="Year",
                             'lat'='Latitude')
  }

  # compute ordering from most to least important vars
  order_df_freq <- var_p %>%
    group_by(var) %>%
    summarise(mean_imp = mean(importance, na.rm = TRUE)) %>%
    arrange(desc(mean_imp))
  
  # apply factor levels
  var_p <- var_p %>%
    mutate(var = factor(var, levels = order_df_freq$var))
  
  # plot
  if(s!=3){
    var_imp_plots_freq[[s]]<-ggerrorplot(var_p, x = "var", y = "importance", 
                                    desc_stat = "mean_sd", 
                                    color = "type",
                                    palette=c("black","red"),
                                    add = "jitter", 
                                    error.plot="pointrange",
                                    add.params = list(alpha=0.3)
    )+
      coord_flip()+
      geom_hline(yintercept = 0,linetype = "dashed")+
      labs(y="Change in OOB error (RMSE)",x="",color="")+
      ylim(c(0,55))+
      theme_bw(base_size=14)+
      theme(
        axis.title.y = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14),
        legend.text = element_text(size=14)
      )
  }else{
    var_imp_plots_freq[[s]]<-ggerrorplot(var_p, x = "var", y = "importance", 
                                   desc_stat = "mean_sd", 
                                   color = "type",
                                   palette=c("black"),
                                   add = "jitter", 
                                   error.plot="pointrange",
                                   add.params = list(alpha=0.3)
  )+
    coord_flip()+
    geom_hline(yintercept = 0,linetype = "dashed")+
    labs(y="Change in OOB error (RMSE)",x="",color="")+
    ylim(c(0,55))+
    theme_bw(base_size=14)+
    theme(
      axis.title.y = element_text(size = 18),
      axis.title.x = element_text(size = 18),
      axis.text.x  = element_text(size = 14),
      axis.text.y  = element_text(size = 14),
      legend.position = "none"
    )
  }
    
 # repeat for max depth
    var_p <- reduce(contrib.perProd.depth[[s]], ~ left_join(.x, .y, by = "var"))%>%
      pivot_longer(cols = -1,names_to = "fold",values_to = "importance")%>%
      mutate(type=case_when(
        var%in%c("lat","elevation_mllw_5","month","year")~"Baseline variable",
        TRUE~"Imagery product variable"
      ),
      var=gsub("`","",var),
      importance=round(sqrt(abs(importance)),2)*sign(importance)
      )
    if(s==1){
      var_p$var<-recode_factor(as.factor(var_p$var),"elevation_mllw_5"="Elevation (MLLW)",
                               "flood_freq_gww"="GWW flooding frequency", 
                               "month"="Month",
                               "year"="Year",
                               'lat'='Latitude')
    }
    if(s==2){
      var_p$var<-recode_factor(as.factor(var_p$var),"elevation_mllw_5"="Elevation (MLLW)",
                               "pc1"="Principal component 1", 
                               "pc2"="Principal component 2", 
                               "pc3"="Principal component 3", 
                               "month"="Month",
                               "year"="Year",
                               'lat'='Latitude')
    }
    if(s==3){
      var_p$var<-recode_factor(as.factor(var_p$var),"elevation_mllw_5"="Elevation (MLLW)",
                               "month"="Month",
                               "year"="Year",
                               'lat'='Latitude')
    }
    
    # compute ordering from most to least important vars
    order_df_depth <- var_p %>%
      group_by(var) %>%
      summarise(mean_imp = mean(importance, na.rm = TRUE)) %>%
      arrange(desc(mean_imp))
    
    # apply factor levels
    var_p <- var_p %>%
      mutate(var = factor(var, levels = order_df_depth$var))
    
    # plot
    if(s!=3){
    var_imp_plots_depth[[s]]<-ggerrorplot(var_p, x = "var", y = "importance", 
                                    desc_stat = "mean_sd", 
                                    color = "type",
                                    palette=c("black","red"),
                                    add = "jitter", 
                                    error.plot="pointrange",
                                    add.params = list(alpha=0.3)
    )+
      coord_flip()+
      geom_hline(yintercept = 0,linetype = "dashed")+
      labs(y="Change in OOB error (RMSE)",x="",color="")+
      ylim(c(0,50))+
      theme_bw(base_size=14)+
      theme(
        axis.title.y = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14),
        legend.text = element_text(size=14)
      )
    }else{
      var_imp_plots_depth[[s]]<-ggerrorplot(var_p, x = "var", y = "importance", 
                                      desc_stat = "mean_sd", 
                                      color = "type",
                                      palette=c("black"),
                                      add = "jitter", 
                                      error.plot="pointrange",
                                      add.params = list(alpha=0.3)
      )+
        coord_flip()+
        geom_hline(yintercept = 0,linetype = "dashed")+
        labs(y="Change in OOB error (RMSE)",x="",color=NULL)+
        ylim(c(0,50))+
        theme_bw(base_size=14)+
        theme(
          axis.title.y = element_text(size = 18),
          axis.title.x = element_text(size = 18),
          axis.text.x  = element_text(size = 14),
          axis.text.y  = element_text(size = 14),
          legend.position = "none"
        )
    }
    
  
  
  
# Plot partial dependence for important variables 
  # now take all the predicted values per variable for each fold and get confidence intervals
  fit_vs_var_all <- do.call('rbind',fit_vs_var.perProd.freq[[s]])%>%
    group_by(var,fold)%>%
    arrange(x)%>%
    mutate(x_break=row_number())%>%
    ungroup()
  
  fit_vs_var_all2 <- group_by(fit_vs_var_all,
                              var,x_break)%>%
    summarise(y_mean=round(mean(y)),
              y_ci=(sd(y)/sqrt(n()))*1.959964,
              x_mean=mean(x))%>%
    ungroup()
  
  if(s==1){
    fit_vs_var_all2$var<-recode_factor(as.factor(fit_vs_var_all2$var),"elevation_mllw_5"="Elevation (MLLW)",
                             "flood_freq_gww"="GWW flooding frequency", 
                             "month"="Month",
                             "year"="Year",
                             'lat'='Latitude')
  }
  if(s==2){
    fit_vs_var_all2$var<-recode_factor(as.factor(fit_vs_var_all2$var),"elevation_mllw_5"="Elevation (MLLW)",
                             "pc1"="Principal component 1", 
                             "pc2"="Principal component 2", 
                             "pc3"="Principal component 3", 
                             "month"="Month",
                             "year"="Year",
                             'lat'='Latitude')
  }
  if(s==3){
    fit_vs_var_all2$var<-recode_factor(as.factor(fit_vs_var_all2$var),"elevation_mllw_5"="Elevation (MLLW)",
                             "month"="Month",
                             "year"="Year",
                             'lat'='Latitude')
  }
  
  
  plot_vars<-head(order_df_freq$var,n=3)
  # now plot the relationships for the most important predictors (partial dep plots)
  p1<-ggplot(fit_vs_var_all2%>%filter(var=="Latitude"), aes(x = x_mean, y = y_mean)) +
    geom_line(linewidth = 1) +
    geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
    ggtitle(plot_caps[s])+
    labs(y="",x="Latitude")+
    ylim(0,100)+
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
    ylim(0,100)+
    theme_classic(base_size=14)+
    theme(
      axis.title.y = element_text(size = 18),
      axis.title.x = element_text(size = 18),
      axis.text.x  = element_text(size = 14),
      axis.text.y  = element_text(size = 14)
    )
  if(s==1){
    p2<-p2+
      labs(y="Percent time flooded",x="Elevation (meters from MLLW)")
  }else{
    p2<-p2+
      labs(x="Elevation (meters from MLLW)")+
      theme(axis.title.y = element_blank())
  }
  if(plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")]=="Year"){
    p3<-ggplot(fit_vs_var_all2%>%filter(var==plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")]), aes(x = x_mean, y = y_mean)) +
      geom_line(linewidth = 1) +
      geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
      labs(y="",x=plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")])+
      ylim(0,150)+
      theme_classic(base_size=14)+
      scale_x_continuous(
        breaks = seq(2023, 2025, by = 1))+
      theme(
        axis.title.y = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14)
      )
  }
  if(plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")]=="Month"){
    p3<-ggplot(fit_vs_var_all2%>%filter(var==plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")]), aes(x = x_mean, y = y_mean)) +
      geom_line(linewidth = 1) +
      geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
      labs(y="",x=plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")])+
      ylim(0,150)+
      theme_classic(base_size=14)+
      scale_x_continuous(
        breaks = seq(1, 12, by = 3))+
      theme(
        axis.title.y = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14)
      )
  }else{
    p3<-ggplot(fit_vs_var_all2%>%filter(var==plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")]), aes(x = x_mean, y = y_mean)) +
      geom_line(linewidth = 1) +
      geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
      labs(y="",x=plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")])+
      ylim(0,150)+
      theme_classic(base_size=14)+
      theme(
        axis.title.y = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14)
      )
  }
  pd_plot_freq[[s]]<-(p1/p2/p3+plot_layout(axes = "collect"))
  
  
  # repeat for depth
  fit_vs_var_all <- do.call('rbind',fit_vs_var.perProd.depth[[s]])%>%
    group_by(var,fold)%>%
    arrange(x)%>%
    mutate(x_break=row_number())%>%
    ungroup()
  
  fit_vs_var_all2 <- group_by(fit_vs_var_all,
                              var,x_break)%>%
    summarise(y_mean=round(mean(y)),
              y_ci=(sd(y)/sqrt(n()))*1.959964,
              x_mean=mean(x))%>%
    ungroup()
  
  if(s==1){
    fit_vs_var_all2$var<-recode_factor(as.factor(fit_vs_var_all2$var),"elevation_mllw_5"="Elevation (MLLW)",
                             "flood_freq_gww"="GWW flooding frequency", 
                             "month"="Month",
                             "year"="Year",
                             'lat'='Latitude')
  }
  if(s==2){
    fit_vs_var_all2$var<-recode_factor(as.factor(fit_vs_var_all2$var),"elevation_mllw_5"="Elevation (MLLW)",
                             "pc1"="Principal component 1", 
                             "pc2"="Principal component 2", 
                             "pc3"="Principal component 3", 
                             "month"="Month",
                             "year"="Year",
                             'lat'='Latitude')
  }
  if(s==3){
    fit_vs_var_all2$var<-recode_factor(as.factor(fit_vs_var_all2$var),"elevation_mllw_5"="Elevation (MLLW)",
                             "month"="Month",
                             "year"="Year",
                             'lat'='Latitude')
  }
  
  
  plot_vars<-head(order_df_depth$var,n=3)
  # now plot the relationships for the most important predictors (partial dep plots)
  p1<-ggplot(fit_vs_var_all2%>%filter(var=="Latitude"), aes(x = x_mean, y = y_mean)) +
    geom_line(linewidth = 1) +
    geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
    ggtitle(plot_caps[s])+
    labs(y="",x="Latitude")+
    ylim(0,150)+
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
    ylim(0,150)+
    theme_classic(base_size=14)+
    theme(
      axis.title.y = element_text(size = 18),
      axis.title.x = element_text(size = 18),
      axis.text.x  = element_text(size = 14),
      axis.text.y  = element_text(size = 14)
    )
  if(s==1){
    p2<-p2+
      labs(y="Flood depth (cm)",x="Elevation (meters from MLLW)")
  }else{
    p2<-p2+
      labs(x="Elevation (meters from MLLW)")+
      theme(axis.title.y = element_blank())
  }
  
  if(plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")]=="Year"){
    p3<-ggplot(fit_vs_var_all2%>%filter(var==plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")]), aes(x = x_mean, y = y_mean)) +
      geom_line(linewidth = 1) +
      geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
      labs(y="",x=plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")])+
      ylim(0,150)+
      theme_classic(base_size=14)+
      scale_x_continuous(
        breaks = seq(2023, 2025, by = 1))+
      theme(
        axis.title.y = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14)
      )
  }
  if(plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")]=="Month"){
    p3<-ggplot(fit_vs_var_all2%>%filter(var==plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")]), aes(x = x_mean, y = y_mean)) +
      geom_line(linewidth = 1) +
      geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
      labs(y="",x=plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")])+
      ylim(0,150)+
      theme_classic(base_size=14)+
      scale_x_continuous(
        breaks = seq(1, 12, by = 3))+
      theme(
        axis.title.y = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14)
      )
  }else{
    p3<-ggplot(fit_vs_var_all2%>%filter(var==plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")]), aes(x = x_mean, y = y_mean)) +
      geom_line(linewidth = 1) +
      geom_ribbon(aes(ymin = y_mean-y_ci, ymax = y_mean+y_ci), alpha = 0.2) +
      labs(y="",x=plot_vars[!plot_vars%in%c("Elevation (MLLW)","Latitude")])+
      ylim(0,150)+
      theme_classic(base_size=14)+
      theme(
        axis.title.y = element_text(size = 18),
        axis.title.x = element_text(size = 18),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14)
      )
  }
  
  pd_plot_depth[[s]]<-(p1/p2/p3+plot_layout(axes = "collect"))
  
}





## 4. write plots and tables with all datasets combined --------------------------

# model performance table
eval.tab_list_freq2<-purrr::map2(
  eval.tab_list_freq,c("GWW model", "NAIP model", "Baseline model"),
  ~ mutate(.x, Model = .y)
)

eval.tab_list_depth2<-purrr::map2(
  eval.tab_list_depth,c("GWW model", "NAIP model", "Baseline model"),
  ~ mutate(.x, Model = .y)
)

eval.tab.freq<-do.call('rbind',eval.tab_list_freq2)%>%
  arrange(rmse)

eval.tab.depth<-do.call('rbind',eval.tab_list_depth2)%>%
  arrange(rmse)



write.csv(eval.tab.freq,paste0(Dir,"Derived Data/Tables/data_prod_evaluation_freq.csv"), row.names = F)
write.csv(eval.tab.depth,paste0(Dir,"Derived Data/Tables/data_prod_evaluation_depth.csv"), row.names = F)


# make plot showing difference between baseline and complex model for each data source

plot1<-ggplot(eval.tab.freq,aes(x=Model))+
  geom_point(aes(y=rmse),size=3)+
  geom_errorbar(
    aes(ymin=rmse-rmse.ci, ymax=rmse+rmse.ci),
    width=0.15,color="red"
  )+
  scale_y_reverse(
    name = "Mean RMSE of predictions ± 95% CI",
    #limits = c(15,0)
  )+
  labs(x=NULL,title="Percent of time flooded")+
  theme_classic(base_size = 14)+
  theme(
    axis.title.y = element_text(size = 18),
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )

plot2<-ggplot(eval.tab.depth,aes(x=Model))+
  geom_point(aes(y=rmse),size=3)+
  geom_errorbar(
    aes(ymin=rmse-rmse.ci, ymax=rmse+rmse.ci),
    width=0.15,color="red"
  )+
  scale_y_reverse(
    name = "Mean RMSE of predictions ± 95% CI",
    #limits = c(15,0)
  )+
  labs(x=NULL,title="Max flood depth (cm)")+
  theme_classic(base_size = 14)+
  theme(
    axis.title.y = element_text(size = 18),
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )


(plot1+plot2)+plot_layout(guides="collect",axis_titles = "collect")
ggsave(paste0(Dir,"Figures/flood_prods_model_perform_comparison.png"),
       width=10,height=7,dpi=300,units = "in")


# variable importance plot for all satellite indicators
((var_imp_plots_freq[[1]]+labs(title="Global Wetland Watch"))/(var_imp_plots_freq[[2]]+labs(title="NAIP principal components"))/(var_imp_plots_freq[[3]]+labs(title="Baseline")))+plot_layout(guides="collect",axis_titles = "collect")
 ggsave(paste0(Dir,"Figures/var_importance_flood_freq.png"),
        width=10,height=12,dpi=300,units = "in")
((var_imp_plots_depth[[1]]+labs(title="Global Wetland Watch"))/(var_imp_plots_depth[[2]]+labs(title="NAIP principal components"))/(var_imp_plots_depth[[3]]+labs(title="Baseline")))+plot_layout(guides="collect",axis_titles = "collect")
 ggsave(paste0(Dir,"Figures/var_importance_flood_depth.png"),
        width=10,height=12,dpi=300,units = "in")


# Combined partial dependence plots
(pd_plot_freq[[1]]|pd_plot_freq[[2]]|pd_plot_freq[[3]])
 ggsave(paste0(Dir,"Figures/partial_dep_flood_freq.png"),
        width=15,height=13,dpi=400,units = "in")

(pd_plot_depth[[1]]|pd_plot_depth[[2]]|pd_plot_depth[[3]])
 ggsave(paste0(Dir,"Figures/partial_dep_flood_depth.png"),
        width=15,height=13,dpi=400,units = "in")
 