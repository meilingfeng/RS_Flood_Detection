


packages <- c('terra','tidyverse','sf','viridis','patchwork','rje','PresenceAbsence','pROC')
invisible(lapply(packages, library, character.only = TRUE))


Dir<-"R:/Emily F/Dissertation/02_ch_flood_risk_detection/Data"

## 1. Load RS data
hls<-read.csv(paste0(Dir,"/Inputs/Environmental_Covariates/HLS_timeseries/HLS_GEEextract/HLS_timeseries_loggers/HLS_timeseries_all_loggers_5mbuff.csv"))%>%
  dplyr::select(-system.index,-.geo,-contains(c("min","mean")),-crd_sys)%>%
  mutate(satellite_date=ymd(gsub("_","-",Date)),
         datetime = ymd_hms(paste(Date, Time), tz = "UTC"))%>%
  filter(!str_detect(logger,"Well6$"))%>%
  rename_with(~ sub("_max$", "", .x))%>%
  dplyr::select(-Date,-Time)%>%
  mutate(logger=case_when(
    grepl("Bass",site)~paste0(substr(site,start=1,stop=4),"_",logger),
    grepl("Thorne",site)~paste0(substr(site,start=1,stop=4),"_",logger),
    grepl("Accabonac",site)~paste0(substr(site,start=1,stop=4),"_",logger),
    logger=="Tidepool"~"Tidepool.Creek",
    logger=="Southern Pool"~"Southern.Pool",
    logger=="Witches Creek"~"Witches.Creek",
    logger=="Ditches"~"Ditches.Creek",
    logger=="Southern Drainage"~"Southern.Drainage",
    TRUE~logger
  ))
# offset was already applied to HLS??


sar<-read.csv(paste0(Dir,"/Inputs/Environmental_Covariates/Sentinel1_timeseries/SAR_timeseries_all_loggers_5mbuff.csv"))%>%
  dplyr::select(-system.index,-.geo,-contains(c("mean")),-crd_sys)%>%
  mutate(satellite_date=ymd(gsub("_","-",Date)),
         datetime = ymd_hms(paste(Date, Time), tz = "UTC"))%>%
  filter(!str_detect(logger,"Well6$"))%>%
  rename_with(~ sub("_min$", "", .x))%>%
  dplyr::select(-Date,-Time)%>%
  mutate(logger=case_when(
    grepl("Bass",site)~paste0(substr(site,start=1,stop=4),"_",logger),
    grepl("Thorne",site)~paste0(substr(site,start=1,stop=4),"_",logger),
    grepl("Accabonac",site)~paste0(substr(site,start=1,stop=4),"_",logger),
    logger=="Tidepool"~"Tidepool.Creek",
    logger=="Southern Pool"~"Southern.Pool",
    logger=="Witches Creek"~"Witches.Creek",
    logger=="Ditches"~"Ditches.Creek",
    logger=="Southern Drainage"~"Southern.Drainage",
    TRUE~logger
  ))




## 2. Transform the spectral bands into flooding indicators
#Create the function that calculates indicators for all pixel summary values
CreateWaterIndices<-function(dat){
  wi<-dat%>%
    mutate(pheno=(GREEN-RED)/(GREEN+RED),
           NDWIflats=(RED-SWIR1)/(RED+SWIR1),
           FLATS=expit(-1.57+(19.97*NDWIflats)+(68.55*pheno)),
           NDWIxu=(GREEN-SWIR1)/(GREEN+SWIR1),
           NDWImcf=(GREEN-NIR)/(GREEN+NIR),
           NDVI= ((NIR-RED)/(NIR+RED)),#make it inverse
           TCWet=(0.1511*BLUE)+(0.1973*GREEN)+(0.3283*RED)+(0.3407*NIR)-(0.7117*SWIR1)-(0.4559*SWIR2),
           WIfisher=1.7204+(171*GREEN)+(3*RED)-(70*NIR)-(45*SWIR1)-(71*SWIR2))%>%
    dplyr::select(-c("pheno","NDWIflats","RED","GREEN","BLUE","NIR","SWIR1","SWIR2"))
  return(wi)
}


hls_ind<-CreateWaterIndices(hls)%>%
  #remove pixels from the same day (usually just a few minutes apart) - take the max- Assume different days are different flood cycles.
  group_by(logger,site,satellite_date)%>%
  filter(NDVI==max(NDVI))%>% #use NDVI because it is one of the most correlated WIs with logger depth
  ungroup()


#For SAR data, make inverse- low backscatter=more water
# also standardize the scales and use the max for each time point
sar_ind<-sar%>%
  mutate(VH=VH*-1,
         VV=VV*-1)%>%
  group_by(logger,site,satellite_date)%>%
  filter(VH==max(VH))%>% #use VH because it is most correlated with logger depth
  ungroup()


#combine all the RS indicators into one dataset
# B) Take the max of pixels from WI dataset that were collected on the same day- less than a few hours apart and probably part of the same tide cycle
all_inds <- hls_ind%>%
  full_join(sar_ind, by = c("logger","site","satellite_date","datetime"))%>%
  # remove any outliers (Difference indicies above 1 and below -1) N=251 out of 152521
  filter(!(NDVI > 1 | NDVI < -1) | is.na(NDVI))%>%
  filter(!(NDWImcf > 1 | NDWImcf < -1) | is.na(NDWImcf))%>%
  filter(!(NDWIxu > 1 | NDWIxu < -1) | is.na(NDWIxu))%>%
  rename(datetime_rs=datetime)



#visualize a time series at one point (expect NIR to be much lower with more water)
sites<-unique(all_inds$site)

plot_dat_hls1<-all_inds%>%
  filter(site %in% sites[[20]] & satellite_date>"2024-01-01"&satellite_date<"2025-01-01" & !(is.na(NDVI)))
plot_dat_hls2<-all_inds%>%
  filter(site %in% sites[[20]] &satellite_date>"2016-01-01"&satellite_date<"2017-01-01" & !(is.na(NDVI)))

p1<-ggplot()+
  geom_line(data=plot_dat_hls1,aes(x=satellite_date, y=NDVI,color=logger))+
  ylim(c(-1,1))+
  labs(title = "2024")+
  theme_bw()

p2<-ggplot()+
  geom_line(data=plot_dat_hls2,aes(x=satellite_date, y=NDVI,color=logger))+
  ylim(c(-1,1))+
  labs(title = "2016")+
  theme_bw()

p2+p1



## 3. Load and format ground truthed flood measures

# Load water logger TS data
logger_dat<-readRDS(paste0(Dir,"/Outputs/Cleaned_water_logger_data/all_water_loggers_15min.rds"))%>%
  mutate(depth=depth2)%>%
  dplyr::select(-depth2)
#logger_dat<-read.csv(paste0(Dir,"/Outputs/Cleaned_water_logger_data/all_water_loggers_15min.csv"))%>%
#mutate(depth=depth2)%>%
#  dplyr::select(-depth2)%>%
#  mutate(datetime = ymd_hms(datetime,tz="UTC")


# remove any outliers
max(logger_dat$depth,na.rm=T)
min(logger_dat$depth,na.rm=T)
hist(logger_dat$depth)

logger_dat2<-logger_dat%>%
  filter(!abs(depth)>9)
hist(logger_dat2$depth)

# fix any site/logger naming discrepancies with logger location data
logger_dat2<-logger_dat2%>%
  mutate(site=case_when(
    site=="Buck"~"Buckaloo",
    site=="Cattus"~"Cattus Island",
    site=="Cedar"~"Cedar Creek",
    site=="Supawna"~"Supawna Meadows",
    site=="Misp"~"Mispillion",
    site=="Dennis"~"Dennis Creek",
    site=="Murder"~"Murderkill",
    site%in%c("PH1","PH2")~"Prime Hook",
    site=="SMM"~"Salt Meadow Marsh",
    site=="PM"~"Port Mahon",
    TRUE~site
  ),
  logger=ifelse(logger=="Sp_Sp_14","SP_SP_14",logger))



# read in elevation surrounding each logger to identify when the marsh surface is likely to be inundated (all within range of elevations taken at franco's loggers, measures at loggers are closer to max, relative differences between loggers appear to be similar
logger_elv<-dplyr::select(read.csv(paste0(Dir,"/Inputs/Environmental_Covariates/Elevation/3DEP_in_buffers/3DEP_all_loggers_5mbuff.csv")),logger, site, elevation=mean)%>%
  #fix any logger naming discrepancies with water TS data
  mutate(logger=case_when(
    grepl("Bass",site)~paste0(substr(site,start=1,stop=4),"_",logger),
    grepl("Thorne",site)~paste0(substr(site,start=1,stop=4),"_",logger),
    grepl("Accabonac",site)~paste0(substr(site,start=1,stop=4),"_",logger),
    logger=="Tidepool"~"Tidepool.Creek",
    logger=="Southern Pool"~"Southern.Pool",
    logger=="Witches Creek"~"Witches.Creek",
    logger=="Ditches"~"Ditches.Creek",
    logger=="Southern Drainage"~"Southern.Drainage",
    TRUE~logger
  ))

# add variable that describes water height above average ground surface surrounding logger (2m buffer)
logger_dat3<-logger_dat2%>%
  left_join(logger_elv, by =c("site","logger"))%>%
  mutate(surf_depth=depth-elevation,
         #add a binary variable signaling when there is likely water on the surface (when the water passes a min of 0-10 cm)
         inund_00=ifelse(surf_depth>=0,1,0),
         inund_02=ifelse(surf_depth>=0.02,1,0),
         inund_04=ifelse(surf_depth>=0.04,1,0),
         inund_06=ifelse(surf_depth>=0.06,1,0),
         inund_08=ifelse(surf_depth>=0.08,1,0),
         inund_10=ifelse(surf_depth>=0.1,1,0))%>%
  filter(!logger%in%c("downstream","21216811-ScRiver_Well6"))#remove records placed at crossings


#any additional missing elevation data are because the site does not have a location point within a marsh (removed loggers near open water)
test2<-logger_dat3%>%
  filter(is.na(elevation))%>%
  group_by(site,logger)%>%
  count()

logger_dat4<-logger_dat3%>%
  filter(!is.na(elevation))


# check sample size
length(unique(logger_dat4$logger)) #131 logger locations
length(unique(logger_dat4$site)) #39 marsh sites
nrow(count(group_by(logger_dat4, site,logger,month))) # 392 monthly flood pattern observations



#visualize time series of surface water
unique(logger_dat4[logger_dat4$site==sites[4],]$month)
unique(logger_dat4[logger_dat4$site==sites[5],]$month)
p1<-ggplot()+
  geom_line(data=logger_dat4%>%dplyr::filter(site==sites[5], month==10),
            aes(x=datetime, y=surf_depth, color=logger))+
  scale_color_brewer(palette="Reds")+
  ylim(c(-1,1))+
  theme_bw()
p2<-ggplot()+
  geom_line(data=logger_dat4%>%dplyr::filter(site==sites[4], month==10),
            aes(x=datetime, y=surf_depth, color=logger))+
  scale_color_brewer(palette="Blues")+
  ylim(c(-1,1))+
  theme_bw()

p1+theme(legend.position="none")+p2+theme(legend.position="none")




## 4. Determine optimal thresholds and max accuracy of RS flood indicators

# first make a dataset with corresponding RS and ground binary flood measures 
  # round RS data to nearest 15 min to align with ground measures
all_inds2<-all_inds%>%
  mutate(datetime = floor_date(datetime_rs, "15 minutes")) 
  # join overlapping logger and RS values
dat_cor<-logger_dat4%>%
  #temporally align spectral observations with each logger record 
  inner_join(all_inds2, by = c("site","logger","datetime")) %>%
  dplyr::select(-unit,-depth,-interval,-elevation,-datetime_rs)


# get the possible thresholds for each RS flood indicator (divide the range into 10)
inds<-c('FLATS','NDWIxu','NDWImcf','NDVI','TCWet','WIfisher','VH','VV')
thresh<-all_inds%>%
  summarise(across(all_of(inds),list(
    min = ~round(min(.x, na.rm = TRUE),1),
    max = ~round(max(.x, na.rm = TRUE),1))))%>%
  pivot_longer(everything(),names_to = c("metric","stat"),names_sep = "_",values_to = "value")%>%
  pivot_wider(names_from = stat,values_from = value)%>%
  group_by(metric)%>%
  mutate(step=(max-min)/10)%>%
  rowwise() %>%
  mutate(
    seq_values = list(as.numeric(seq(min, max, by = step)[-c(1,11)]))
  ) %>%
  ungroup()
thresh_list<-thresh$seq_values
names(thresh_list)<-thresh$metric

#Look at HLS and SAR data separately since they don't have overlapping datetimes
hls_cor<-dat_cor%>%filter(!is.na(FLATS))
sar_cor<-dat_cor%>%filter(!is.na(VV))

#list the different ground truthed flood measures (based on different min flooding depths)
dep_vars<-names(sar_cor)[grepl("inund",names(sar_cor))]
#list the different RS flooding indicators
hls_indep_vars<-inds[1:6]
sar_indep_vars<-inds[7:8]

#now we want to test if our ground threshold of flooding, the type of RS indicator, 
# and the RS threshold of flooding impact our ability to predict ground flooding with RS
#make a df of every combo of:
# 1. ground flood threshold (dependent var)
# 2. type of rs flood indicators (independent var)
# 3. threshold to apply to the rs flood indicators
hls_model_grid <- expand_grid(
  dep   = dep_vars,
  indep = hls_indep_vars
) %>%
  mutate(
    thresholds = map(indep, ~ thresh_list[[.x]])
  ) %>%
  unnest(thresholds) %>%
  rename(threshold=thresholds)
sar_model_grid <- expand_grid(
  dep   = dep_vars,
  indep = sar_indep_vars
) %>%
  mutate(
    thresholds = map(indep, ~ thresh_list[[.x]])
  ) %>%
  unnest(thresholds) %>%
  rename(threshold=thresholds)

# now make a GLM for each combo of dependent var and independent var with diff thresholds.
# GLM because we are testing if the presence of flooding detected by RS corresponds linearly flooding observed on the ground.
hls_models <- hls_model_grid %>%
  mutate(
    model = pmap(
      list(dep, indep, threshold),
      function(x,y,z){
        # .x= dep, .y=indep, .z=threshold
        bin_var <- ifelse(hls_cor[[y]] > z, 1, 0)
        glm(hls_cor[[x]] ~ bin_var , 
            family = binomial(link="logit")
            )
      }
    )
  )
sar_models <- sar_model_grid %>%
  mutate(
    model = pmap(
      list(dep, indep, threshold),
      function(x,y,z){
        # .x= dep, .y=indep, .z=threshold
        bin_var <- ifelse(sar_cor[[y]] > z, 1, 0)
        glm(sar_cor[[x]] ~ bin_var , 
            family = binomial(link="logit")
        )
      }
    )
  )

# last, calculate the rmse for each model to test if the different parameters reduce rmse (increase accuracy)
rmse <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2, na.rm = TRUE))
}



hls_results <- hls_models %>%
  mutate(
    pred = map(model, ~ predict(.x, type = "response")),
    #rmse = map2_dbl(dep, pred, ~ round(auc(hls_cor[[.x]], .y),3))
    rmse= map2_dbl(dep,pred, function(x,y){
      z<-data.frame(id=1:length(hls_cor[[x]]), obs=hls_cor[[x]], pred=y)
    # get optimal threshold for Maximizing percent correctly classified
    thr<-optimal.thresholds(z,opt.methods = c("MaxSens+Spec"))
    accu<-presence.absence.accuracy(z,threshold = unlist(thr[,2]))
    accu[, -c(1, 2)] <- signif(accu[, -c(1, 2)], digits = 3)
    return(accu[["PCC"]])
    })
  ) %>%
  dplyr::select(dep, indep, threshold, rmse)%>%
  mutate(flooded_def_cm=case_when(
    dep=="inund_00"~0,
    dep=="inund_02"~2,
    dep=="inund_04"~4,
    dep=="inund_06"~6,
    dep=="inund_08"~8,
    dep=="inund_10"~10,
  ))%>%
  dplyr::select(-dep)

sar_results <- sar_models %>%
  mutate(
    pred = map(model, ~ predict(.x, type = "response")),
    #rmse = map2_dbl(dep, pred, ~ round(auc(sar_cor[[.x]], .y),3))
    rmse=map2_dbl(dep,pred, function(x,y){
      z<-data.frame(id=1:length(sar_cor[[x]]), obs=sar_cor[[x]], pred=y)
      # get optimal threshold for Maximizing percent correctly classified
      thr<-optimal.thresholds(z,opt.methods = c("MaxSens+Spec"))
      accu<-presence.absence.accuracy(z,threshold = unlist(thr[,2]))
      accu[, -c(1, 2)] <- signif(accu[, -c(1, 2)], digits = 3)
      return(accu[["PCC"]])
    })
  ) %>%
  dplyr::select(dep, indep, threshold, rmse)%>%
  mutate(flooded_def_cm=case_when(
    dep=="inund_00"~0,
    dep=="inund_02"~2,
    dep=="inund_04"~4,
    dep=="inund_06"~6,
    dep=="inund_08"~8,
    dep=="inund_10"~10,
  ))%>%
  dplyr::select(-dep)

results2<-rbind(sar_results,hls_results)%>%
  filter(indep!="NDVI")%>%
  mutate(indep=factor(case_when(
    indep=="FLATS"~"FLATS index",
    indep=="NDWImcf"~"McFeeter index",
    indep=="NDWIxu"~"Xu index",
    indep=="WIfisher"~"Optical index",
    indep=="TCWet"~"Tasseled cap",
    indep=="VV"~"VV",
    indep=="VH"~"Radar index",
  ),levels=c(
    "FLATS index", "McFeeter index","Xu index","Tasseled cap", "Optical index","Radar index", "VV"
  )))
#plot results to see the effects of each parameter on RS water indicator accuracy
p_thresh<-ggplot(results2%>%filter(indep%in%c("Radar index","Optical index")), aes(threshold, flooded_def_cm)) +                           
  geom_tile(aes(fill = rmse))+
  facet_wrap(~indep,scales="free_x",nrow=1)+
  viridis::scale_fill_viridis()+
  labs(x="Water indicator threshold",y="Logger flooding threshold (cm)", fill="Area under the curve\n(AUC)")+
  theme_bw(base_size=20)+
  guides(
    fill = guide_colourbar(
      barwidth = unit(8, "cm"),
      barheight = unit(0.8, "cm")
    )
  )+
  theme(
    legend.position = "top",
    legend.direction = "horizontal",
    legend.title = element_text(size = 20),
    legend.text  = element_text(size = 20)
  )
ggsave("R:/Emily F/Dissertation/02_ch_flood_risk_detection/Results/Figures/threshold_WIind_AUC_comparison_top2.png",
       width=8,height=6,dpi=300,units = "in")

#plot results to see the effects of each parameter on RS water indicator accuracy
p_thresh_op<-ggplot(results2%>%filter(indep%in%c("Optical index")& flooded_def_cm==0), aes(x=threshold, y=100*rmse)) +                           
  geom_line()+
  geom_vline(xintercept =results3[results3$indep=="Optical index",]$threshold, color="red",linetype=2)+
  labs(x="Threshold defining flooding",y="% floods and non-floods\ncorrectly classified",title="Optical indicator")+
  theme_bw(base_size=20)+
  ylim(c(40,70))
p_thresh_rad<-ggplot(results2%>%filter(indep%in%c("Radar index")& flooded_def_cm==0), aes(x=threshold, y=100*rmse)) +                           
  geom_line()+
  geom_vline(xintercept = results3[results3$indep=="Radar index",]$threshold, color="red",linetype=2)+
  labs(x="Threshold defining flooding",y="% floods and non-floods\ncorrectly classified", title="Radar data (VH polarization)")+
  theme_bw(base_size=20)+
  ylim(c(40,70))
(p_thresh_rad)+  plot_layout(
  guides = "collect",
  axis_titles = "collect"
)
ggsave("R:/Emily F/Dissertation/02_ch_flood_risk_detection/Results/Figures/threshold_WIind_AUC_comparison_top2.png",
       width=6,height=4,dpi=300,units = "in")
#using a higher threshold of ground truthed flooding improves prediction the most 
#   (use min of 10 cm/~4 inches of water on the marsh to count as flooded)
# type of RS flood indicator has some affect on accuracy
#   (FLATs, NDWIxu, NDWImcf, and WFisher are best, drop TCwet and NDVI)
# threshold sensitivity varies by flood indicator, but typically 1 threshold optimizes, espcially for NDWI and Wfisher.
# Select the threshold that minimizes RMSE for each RS indicator
results3<-results2%>%
  #filter(indep%in%c("FLATS","NDWImcf","NDWIxu","WIfisher")&flooded_def_cm==10)%>%
  filter(indep%in%c("Radar index","Optical index")&flooded_def_cm==0)%>%
  group_by(indep)%>%
  filter(rmse==max(rmse))%>%
  dplyr::select(indep,threshold)%>%
  distinct(indep,.keep_all = T)

#calculate % correctly classified for best indicators
hls_cor2<-hls_cor%>%
  mutate(WIfisher=ifelse(WIfisher>=results3[results3$indep=="Optical index",]$threshold,1,0)
         )
sar_cor2<-sar_cor%>%
  mutate(VH=ifelse(VH>=results3[results3$indep=="Radar index",]$threshold,1,0)
  )

vh_mod<-glm(inund_10 ~ VH, 
    data=sar_cor2,
    family = binomial(link="logit"))
vh_preds<-data.frame(id=row.names(sar_cor2), obs=sar_cor2$inund_10, pred=predict(vh_mod, type = "response"))
# get optimal threshold for Maximizing percent correctly classified (while this can have issues in unbalanced prevalence (over predicting 0 for rare species), our data is balanced)

thr.vh<-optimal.thresholds(vh_preds,opt.methods = c("MaxSens+Spec"))
accu.vh<-presence.absence.accuracy(vh_preds,threshold = unlist(thr.vh[,2]))
accu.vh[, -c(1, 2)] <- signif(accu.vh[, -c(1, 2)], digits = 3)
accu.vh
fisher_mod<-glm(inund_10 ~ WIfisher, 
            data=hls_cor2,
            family = binomial(link="logit"))
fisher_preds<-data.frame(id=row.names(hls_cor2), obs=hls_cor2$inund_10, pred=predict(fisher_mod, type = "response"))
thr.fisher<-optimal.thresholds(fisher_preds,opt.methods = c("MaxSens+Spec"))
accu.fisher<-presence.absence.accuracy(fisher_preds,threshold = unlist(thr.fisher[,2]))
accu.fisher[, -c(1, 2)] <- signif(accu.fisher[, -c(1, 2)], digits = 3)
accu.fisher

library(lme4)
vh_mod<-glmer(inund_10~VH+(1+VH|site),data=sar_cor2,family=binomial(link="logit"))
round(rmse(sar_cor2$inund_10, predict(vh_mod,type="response")),3)

fisher_mod<-glmer(inund_10~WIfisher+(1+WIfisher|site),data=hls_cor2,family=binomial(link="logit"))
round(rmse(hls_cor2$inund_10, predict(fisher_mod,type="response")),3)


#how do predictions compare with true response
plot(density(hls_cor2$inund_10), xlim=c(0, 1), ylim=c(0, 1), main='y_hat')
lines(density(predict(fisher_mod, type='response')), col='red')

#do residuals increase with spatial/temporal patterns? want no pattern
sar_cor2$vh_resid<-residuals(vh_mod, type='response')
hls_cor2$fisher_resid<-residuals(fisher_mod, type='response')

ggplot(hls_cor2,aes(x=site,y=fisher_resid))+
  geom_boxplot(outlier.alpha = 0.5)
ggplot(sar_cor2,aes(x=site,y=vh_resid))+
  geom_boxplot(outlier.alpha = 0.5)

ggplot(hls_cor2,aes(x=as.factor(month),y=fisher_resid))+
  geom_boxplot()
ggplot(sar_cor2,aes(x=as.factor(month),y=vh_resid))+
  geom_boxplot()


# do residuals increase with predictions? want no pattern
scatter.smooth(predict(flats_mod, type='response'), residuals(flats_mod, type='response'), col='gray')
scatter.smooth(predict(vh_mod, type='response'), residuals(vh_mod, type='response'), col='gray')


#scatter plot spectral data + logger data to visualize correlation.
p1<-ggplot(hls_cor,aes(x=WIfisher,y=surf_depth))+
  geom_point(aes(color=site))+
  geom_smooth(method = "lm",se=F,aes(color=site))+
  geom_vline(xintercept = results3[results3$indep=="WIfisher",]$threshold, color="black",linetype=2)+
  geom_hline(yintercept = 0, color="black",linetype=2)+
  labs(y="Water depth (m) relative to marsh surface (0-m)",x="Optical water indicator (Fisher)")+
  #geom_smooth(method = "lm",se=T, color="black")+
  theme_bw()+theme(legend.position="none")
p2<-ggplot(sar_cor,aes(x=VH,y=surf_depth))+
  geom_point(aes(color=site))+
  geom_smooth(method = "lm",se=F,aes(color=site))+
  geom_vline(xintercept = results3[results3$indep=="VH",]$threshold, color="black",linetype=2)+
  geom_hline(yintercept = 0, color="black",linetype=2)+
  labs(y="Water depth (m) relative to marsh surface (0-m)",x="Synthetic-aperture radar water indicator (VH)")+
  #geom_smooth(method = "lm",se=T, color="black")+
  theme_bw()+theme(legend.position="none")

p1/p2
ggsave(filename = paste0(Dir,"/Results/Figures/surf_depth_and_WI_Corr.jpeg"), width = 6, height=6, dpi = "retina")

#print correlation
summarise(hls_cor, across(c("FLATS","NDWImcf","NDWIxu","WIfisher"), ~ cor(surf_depth, ., use="complete.obs")))
summarise(sar_cor, across(c("VH","VV"), ~ cor(surf_depth, ., use="complete.obs")))
  #correlation between RS indicators and flood depth varies a lot by site
  # is correlation lower at sites where floods are shallower? calculate by site and then compare by max surf_depth

  #

hls_cor_by_site<-hls_cor%>%
  group_by(site)%>%
  summarise(across(c("FLATS","NDWImcf","NDWIxu","WIfisher"), ~ cor(surf_depth, ., use="complete.obs")))
sar_cor_by_site<-sar_cor%>%
  group_by(site)%>%
  summarise(across(c("VV","VH"), ~ cor(surf_depth, ., use="complete.obs")))

ggplot(hls_cor_by_site,aes(x=WIfisher))+
  geom_histogram(alpha = 0.4, position = "identity",fill="darkgreen")+
  geom_histogram(data=sar_cor_by_site, aes(x=VH),alpha = 0.4, position = "identity",fill="darkblue")+
  labs(x="Correlation between water indicator and actual water depth",y="Number of sites")+
  theme_bw()

hls_cor_by_site%>%
  summarise(across(c("FLATS","NDWImcf","NDWIxu","WIfisher"), list(avg=mean,min=min,max=max)))%>%
  pivot_longer(everything(),names_to = c("metric","stat"),names_sep = "_",values_to = "correlation")%>%
  pivot_wider(values_from = correlation,names_from = stat)

sar_cor_by_site%>%
  summarise(across(c("VV","VH"), list(avg=mean,min=min,max=max)))%>%
  pivot_longer(everything(),names_to = c("metric","stat"),names_sep = "_",values_to = "correlation")%>%
  pivot_wider(values_from = correlation,names_from = stat)
#SAR appears to be better than optical at detecting when there is water on the marsh. optical seems better at detecting how much water is on the marsh, but has trouble detecting when there is water at small amounts.


log_locs<-st_read(paste0(Dir,"/Inputs/Water_Loggers/all_logger_locations.shp"))%>%
  #fix any logger naming discrepancies with water TS data
  mutate(logger=case_when(
    grepl("Bass",site)~paste0(substr(site,start=1,stop=4),"_",logger),
    grepl("Thorne",site)~paste0(substr(site,start=1,stop=4),"_",logger),
    grepl("Accabonac",site)~paste0(substr(site,start=1,stop=4),"_",logger),
    logger=="Tidepool"~"Tidepool.Creek",
    logger=="Southern Pool"~"Southern.Pool",
    logger=="Witches Creek"~"Witches.Creek",
    logger=="Ditches"~"Ditches.Creek",
    logger=="Southern Drainage"~"Southern.Drainage",
    TRUE~logger
  ))
log_locs2<-data.frame(logger=log_locs$logger, lat=st_coordinates(log_locs)[,"Y"])
hls_cor_by<-hls_cor%>%
  left_join(log_locs2,by="logger")%>%
  group_by(site)%>%
  summarise(across(c("FLATS","NDWImcf","NDWIxu","WIfisher"), ~ cor(surf_depth, ., use="complete.obs")),
            lat=mean(lat),
            depth_max=max(surf_depth),
            depth_range=max(surf_depth)-min(surf_depth),
            ndvi=max(NDVI))%>%
  filter(!is.na(lat))

sar_cor_by<-sar_cor%>%
  left_join(log_locs2,by="logger")%>%
  group_by(site)%>%
  summarise(across(c("VH"), ~ cor(surf_depth, ., use="complete.obs")),
            lat=mean(lat),
            depth_max=max(surf_depth),
            depth_range=max(surf_depth)-min(surf_depth))%>%
  filter(!is.na(lat))%>%
  left_join(hls_cor_by%>%dplyr::select(site,ndvi),by="site")

### PLOT 1 - correlation appears to be influenced by vegetation cover and tidal amplitude
ggplot(hls_cor_by, aes(x=depth_range,y=WIfisher))+
  geom_point(size=3.5,aes(color=depth_max))+
  scale_color_viridis(end = 0.9)+
  labs(y="Correlation between WIfisher and water depth",x="Range of flood depths at site",color="Max water depth at site")+
  theme_bw(base_size = 12)

ggplot(sar_cor_by, aes(x=depth_range,y=VH))+
  geom_point(size=3.5,aes(color=depth_max))+
  scale_color_viridis(end = 0.9)+
  labs(y="Correlation between VH and water depth",x="Range of flood depths at site",color="Max water depth at site")+
  theme_bw(base_size = 12)

plot(hls_cor_by$lat,hls_cor_by$WIfisher) #does not vary by lat, slight increase in cor with sites that have higher tidal amp
plot(sar_cor_by$lat,sar_cor_by$VH)
plot(hls_cor_by$ndvi,hls_cor_by$WIfisher)# does not vary by vegetation characteristics
plot(sar_cor_by$ndvi,sar_cor_by$VH)
plot(hls_cor_by$depth_max,hls_cor_by$WIfisher)
plot(sar_cor_by$depth_max,sar_cor_by$VH)

summarise(hls_cor2, across(c("WIfisher"), ~ cor(inund_10, ., use="complete.obs")))
summarise(sar_cor2, across(c("VH"), ~ cor(inund_10, ., use="complete.obs")))
hls_cor_by_site2<-hls_cor2%>%
  group_by(site)%>%
  summarise(across(c("WIfisher"), ~ cor(inund_10, ., use="complete.obs")))
sar_cor_by_site2<-sar_cor2%>%
  group_by(site)%>%
  summarise(across(c("VH"), ~ cor(inund_10, ., use="complete.obs")))

hist(hls_cor_by_site2$WIfisher)
hist(sar_cor_by_site2$VH)

hls_cor_by_site%>%
  summarise(across(c("FLATS","NDWImcf","NDWIxu","WIfisher"), list(avg=mean,min=min,max=max)))%>%
  pivot_longer(everything(),names_to = c("metric","stat"),names_sep = "_",values_to = "correlation")%>%
  pivot_wider(values_from = correlation,names_from = stat)
sar_cor_by_site%>%
  summarise(across(c("VH"), list(avg=mean,min=min,max=max)))%>%
  pivot_longer(everything(),names_to = c("metric","stat"),names_sep = "_",values_to = "correlation")%>%
  pivot_wider(values_from = correlation,names_from = stat)


  # Next, create a ground and RS dataset that measure the monthly % flood patterns at each logger
# a) format the data
#------------------
#check how image availability changes with different time windows
all_inds_w_periods<-all_inds%>%
  mutate(month=as.character(month(datetime_rs)),
         year=as.character(year(datetime_rs)),
         season=case_when(
           month%in%c(12,1,2)~"winter",
           month%in%c(3,4,5)~"spring",
           month%in%c(6,7,8)~"summer",
           month%in%c(9,10,11)~"fall"),
         int_3yr=case_when(
           year%in%c(2016:2019)~"2019",
           year%in%c(2020:2022)~"2022",
           year%in%c(2023:2025)~"2025"),
         int_5yr=case_when(
           year%in%c(2016:2020)~"2020",
           year%in%c(2021:2025)~"2025"),
         VH=ifelse(VH>=results3[results3$indep=="Radar index",]$threshold,1,0),
         WIfisher=ifelse(WIfisher>=results3[results3$indep=="Optical index",]$threshold,1,0))
all_inds_periods_long<-all_inds_w_periods%>%
  mutate(season=paste0(season,"_",year),
         season_int_3yr=paste0(season,"_",int_3yr),
         season_int_5yr=paste0(season,"_",int_5yr),
         month=paste0(month,"_",year))%>%
  pivot_longer(contains(c("season","int_","month","year")),names_to = "period",values_to = "time")%>%
  group_by(logger,period,time)%>%
  summarise(HLS=sum(!is.na(WIfisher)),
            Sent1=sum(!is.na(VH)))%>%
  pivot_longer(c(HLS,Sent1),names_to = "Sensor", values_to = "N_Pixels")%>%
  ungroup()%>%
  mutate(period=fct_reorder(period, N_Pixels, .desc = T))


ggplot(dat=all_inds_periods_long, aes(x=period, y = N_Pixels))+
  geom_boxplot(aes(color=Sensor))+
  geom_jitter(aes(color=Sensor),position=position_jitter(0.2),alpha = 0.1)+
  theme_bw(base_size = 12)+
  labs(x="Number of weeks in time window", y="Number of clear pixels")

#ggsave(filename = paste0(Dir,"/Results/Figures/clear_pixel_availability_by_sensor.jpeg"), width = 7, height=6, dpi = "retina")


#summarize flood freq in 1 month intervals
hls_monthly_flood<-all_inds_w_periods%>%
  group_by(logger)%>%
  
  group_by(site,logger,month,year)%>%
  #look at proportion flooded, could also look at relative flooding (spatiotemporal), if few observations make it difficult to estimate exact % flooded- didn't have an impact
  summarise(VH_pct_flood_1mo=round(sum(VH,na.rm=T)/n(),3),
            WIfisher_pct_flood_1mo=round(sum(WIfisher,na.rm=T)/n(),3),
            n_obs_days=n())%>%
  ungroup()
  #mutate(FLATS_pct_flood_z=round(FLATS_pct_flood-mean(FLATS_pct_flood)/sd(FLATS_pct_flood),3),
  #       NDWImcf_pct_flood_z=round(NDWImcf_pct_flood-mean(NDWImcf_pct_flood)/sd(NDWImcf_pct_flood),3),
  #       NDWIxu_pct_flood_z=round(NDWIxu_pct_flood-mean(NDWIxu_pct_flood)/sd(NDWIxu_pct_flood),3),
  #       WIfisher_pct_flood_z=round(WIfisher_pct_flood-mean(WIfisher_pct_flood)/sd(WIfisher_pct_flood),3))

#library(slider)
#hls_monthly_flood_2 <- hls_monthly_flood %>%
#  mutate(month_date = as.Date(paste(year, month, "01", sep = "-")))%>%
#  arrange(site, logger, month_date) %>%
#  group_by(site,logger) %>%
#  mutate(
#    WIfisher_pct_flood_3mo = slide_index_dbl(
#      .x = WIfisher_pct_flood_1mo,
#      .i = month_date,
#      .f = mean,
#      .before = months(1),
#      .after  = months(1),
#      .complete = TRUE
#    ),
#    VH_pct_flood_3mo = slide_index_dbl(
#      .x = VH_pct_flood_1mo,
#      .i = month_date,
#      .f = mean,
#      .before = months(1),
#      .after  = months(1),
#      .complete = TRUE
#    )
#  )

#summarize flood freq in seasonal within year intervals
hls_monthly_flood_2<-all_inds_w_periods%>%
  group_by(site,logger,season,year)%>%
  mutate(VH_pct_flood_season=round(sum(VH,na.rm=T)/n(),3),
         WIfisher_pct_flood_season=round(sum(WIfisher,na.rm=T)/n(),3))%>%
  ungroup()%>%
  distinct(site,logger,month,year,.keep_all = T)%>%
  dplyr::select(site,logger,month,year,ends_with("season"))%>%
  left_join(hls_monthly_flood,by=c("site","logger","month","year"))

#summarize flood freq in 1, 3, 5, and 10 year intervals
hls_monthly_flood_3<-all_inds_w_periods%>%
  group_by(site,logger,int_3yr)%>%
  #does increasing the amount of time/observations improve accuracy? test within year, 1 year, and 3 year
  mutate(WIfisher_pct_flood_3yr=round(sum(WIfisher,na.rm=T)/n(),3),
         VH_pct_flood_3yr=round(sum(VH,na.rm=T)/n(),3))%>%
  ungroup()%>%
  group_by(site,logger,int_5yr)%>%
  #does increasing the amount of time/observations improve accuracy? test within year, 1 year, and 3 year
  mutate(WIfisher_pct_flood_5yr=round(sum(WIfisher,na.rm=T)/n(),3),
         VH_pct_flood_5yr=round(sum(VH,na.rm=T)/n(),3))%>%
  ungroup()%>%
  group_by(site,logger,year)%>%
  mutate(WIfisher_pct_flood_1yr=round(sum(WIfisher,na.rm=T)/n(),3),
         VH_pct_flood_1yr=round(sum(VH,na.rm=T)/n(),3))%>%
  ungroup()%>%
  group_by(site,logger)%>%
  #does increasing the amount of time/observations improve accuracy? test within year, 1 year, and 3 year
  mutate(WIfisher_pct_flood_10yr=round(sum(WIfisher,na.rm=T)/n(),3),
         VH_pct_flood_10yr=round(sum(VH,na.rm=T)/n(),3))%>%
  ungroup()%>%
  distinct(site,logger,month,year,.keep_all = T)%>%
  dplyr::select(site,logger,month,year,ends_with("yr"))%>%
  left_join(hls_monthly_flood_2,by=c("site","logger","month","year"))

hls_monthly_flood_4<-all_inds_w_periods%>%
  group_by(site,logger,season,int_3yr)%>%
  # is seasonal variation also important? or just more time/observations? expect 3yr seasonal to out perform 1 year seasonal and 3 yr
  mutate(WIfisher_pct_flood_season_3yr=round(sum(WIfisher,na.rm=T)/n(),3),
         VH_pct_flood_season_3yr=round(sum(VH,na.rm=T)/n(),3))%>%
  ungroup()%>%
  group_by(site,logger,season,int_5yr)%>%
  # is seasonal variation also important? or just more time/observations? expect 3yr seasonal to out perform 1 year seasonal and 3 yr
  mutate(WIfisher_pct_flood_season_5yr=round(sum(WIfisher,na.rm=T)/n(),3),
         VH_pct_flood_season_5yr=round(sum(VH,na.rm=T)/n(),3))%>%
  ungroup()%>%
  group_by(site,logger,season)%>%
  # is seasonal variation also important? or just more time/observations? expect 3yr seasonal to out perform 1 year seasonal and 3 yr
  mutate(WIfisher_pct_flood_season_10yr=round(sum(WIfisher,na.rm=T)/n(),3),
         VH_pct_flood_season_10yr=round(sum(VH,na.rm=T)/n(),3))%>%
  ungroup()%>%
  distinct(site,logger,month,year,.keep_all = T)%>%
  dplyr::select(site,logger,month,year,contains("season_"))%>%
  left_join(hls_monthly_flood_3,by=c("site","logger","month","year"))
hls_monthly_flood_4<-mutate(hls_monthly_flood_4,
                            month=as.numeric(month),
                            year=as.numeric(year))


logger_monthly_flood<-logger_dat4%>%
  mutate(year=year(datetime))%>%
  group_by(site,logger,month,year)%>%
  #look at proportion flooded, could also look at relative flooding (spatiotemporal), if few observations make it difficult to estimate exact % flooded
  summarise(pct_flood=round(sum(inund_10,na.rm=T)/n(),3),
            #we only kept full months, so every month should have the full n days
            n_obs_days=time_length(lubridate::interval(floor_date(min(datetime),unit="month"),ceiling_date(min(datetime),unit="month",change_on_boundary = T)),"days"))%>%
  ungroup()#%>%
  #mutate(pct_flood_z=round(pct_flood-mean(pct_flood)/sd(pct_flood),3))

monthly_flood_join<-left_join(logger_monthly_flood,hls_monthly_flood_4,by=c("site","logger","month","year"))



## Model % logger flooding as a function of % RS flooding, avg growing season NDVI, and elevation
#-----------------------------------------------------------------------------------------------------
library(car)
library(gbm)
library(dismo)
library(PresenceAbsence)
library(ggpubr)

NDVI_avg<-all_inds%>%
  mutate(month=month(datetime_rs),
         year=year(datetime_rs))%>%
  filter(month%in%c(5:9))%>%
  group_by(site,logger,year)%>%
  mutate(NDVI_avg=mean(NDVI,na.rm=T))%>%
  ungroup()%>%
  dplyr::select(site,logger,year,NDVI_avg)%>%
  arrange(site,logger,year)
NDVI_avg2<-NDVI_avg%>%
  distinct(.keep_all = T)%>%
  group_by(site,logger)%>%
  mutate(NDVI_avg_1lead=lead(NDVI_avg,1),
         NDVI_avg_2lead=lead(NDVI_avg,2),
         NDVI_avg_3lead=lead(NDVI_avg,3),
         NDVI_avg_4lead=lead(NDVI_avg,4),
         NDVI_avg_5lead=lead(NDVI_avg,5),
         NDVI_avg_6lead=lead(NDVI_avg,6))%>%
  ungroup()%>%
  dplyr::select(site,logger,year,NDVI_avg_1lead,NDVI_avg_2lead,NDVI_avg_3lead,NDVI_avg_4lead,NDVI_avg_5lead)

monthly_flood_join2<-monthly_flood_join%>%
  left_join(NDVI_avg,by=c("site","logger","year"))%>%
  distinct(.keep_all = T)%>%
  left_join(NDVI_avg2,by=c("site","logger","year"))%>%
  distinct(.keep_all = T)%>%
  left_join(logger_elv,by=c("site","logger"))

## does GWW data improve accuracy?
logger_gww<-dplyr::select(read.csv(paste0(Dir,"/Inputs/Environmental_Covariates/GWW/GWW_in_buffers/tideFreq_all_loggers_5mbuff.csv")),logger, site, period,intertidal_mean)%>%
  #fix any logger naming discrepancies with water TS data
  mutate(logger=case_when(
    grepl("Bass",site)~paste0(substr(site,start=1,stop=4),"_",logger),
    grepl("Thorne",site)~paste0(substr(site,start=1,stop=4),"_",logger),
    grepl("Accabonac",site)~paste0(substr(site,start=1,stop=4),"_",logger),
    logger=="Tidepool"~"Tidepool.Creek",
    logger=="Southern Pool"~"Southern.Pool",
    logger=="Witches Creek"~"Witches.Creek",
    logger=="Ditches"~"Ditches.Creek",
    logger=="Southern Drainage"~"Southern.Drainage",
    TRUE~logger
  ),
  year=case_when(
    period=="17_19"~2019,
    period=="20_22"~2022,
    period=="23_25"~2025
  ))
logger_gww2<-logger_gww%>%
  mutate(year=case_when(
    period=="17_19"~2018,
    period=="20_22"~2021,
    period=="23_25"~2024))%>%
  rbind(logger_gww)
logger_gww3<-logger_gww2%>%
  mutate(year=case_when(
    period=="17_19"~2017,
    period=="20_22"~2020,
    period=="23_25"~2023))%>%
  rbind(logger_gww2)%>%
  dplyr::select(-period)
monthly_flood_join2<-monthly_flood_join2%>%
  left_join(logger_gww3,by=c("site","logger","year"))%>%
  distinct()

#Create objects to hold BRT parameters for each fold
n.trees<-c()
lrs<-c()
contrib<-list()
d.brt<-list()
error<-c()


# select all predictors and response
# is there a tradeoff between localized observations and greater sample sizes? Test different time windows from local to long
prd_var_time<-list("WIfisher_pct_flood_1mo","WIfisher_pct_flood_season","WIfisher_pct_flood_1yr","WIfisher_pct_flood_3yr","WIfisher_pct_flood_5yr","WIfisher_pct_flood_10yr",
                   "WIfisher_pct_flood_season_3yr","WIfisher_pct_flood_season_5yr","WIfisher_pct_flood_season_10yr",
                   "VH_pct_flood_1mo","VH_pct_flood_season","VH_pct_flood_1yr","VH_pct_flood_3yr","VH_pct_flood_5yr","VH_pct_flood_10yr",
                   "VH_pct_flood_season_3yr","VH_pct_flood_season_5yr","VH_pct_flood_season_10yr",
                   "NDVI_avg","NDVI_avg_1lead","NDVI_avg_2lead","NDVI_avg_3lead",
                   "intertidal_mean")
mod_name_time<-c("Fisher % flooded (monthly)" ,"Fisher % flooded (season)","Fisher % flooded (annual)","Fisher % flooded (3 year)","Fisher % flooded (5 year)","Fisher % flooded (10 year)",
                 "Fisher % flooded (3 year season)","Fisher % flooded (5 year season)","Fisher % flooded (10 year season)",
                 "VH % flooded (monthly)" ,"VH % flooded (season)","VH % flooded (annual)","VH % flooded (3 year)","VH % flooded (5 year)","VH % flooded (10 year)",
                 "VH % flooded (3 year season)","VH % flooded (5 year season)","VH % flooded (10 year season)",
                 "Vegetation index (annual)", "Vegetation index (1 year)","Vegetation index  (2 year)","Vegetation index  (3 year)",
                 "Global Wetland Watch % flooded (3 year)")

prd_var_type<-list("VH_pct_flood_5yr","WIfisher_pct_flood_5yr",
                   "NDVI_avg_2lead", "elevation", c("NDVI_avg_2lead","elevation"),
                   c("NDVI_avg_2lead","VH_pct_flood_5yr"),c("NDVI_avg_2lead","WIfisher_pct_flood_5yr"),
                   c("elevation","VH_pct_flood_5yr"),c("elevation","WIfisher_pct_flood_5yr"),
                   c("NDVI_avg_2lead","elevation","WIfisher_pct_flood_5yr"),c("NDVI_avg_2lead","elevation","VH_pct_flood_5yr"))
mod_name_type<-c("inundation  (radar indicator, 5-years)" ,"Fisher % flooded",
                 "vegetation (2-year lag)", "elevation",
                 "elevation + vegetation",
                 "vegetation + radar index % flooded","vegetation + Fisher % flooded",
                 "elevation + radar index % flooded","elevation + Fisher % flooded",
                 "elevation + vegetation + radar index % flooded","elevation + vegetation + Fisher % flooded")


prd_var<-prd_var_time
resp_var<-"pct_flood"

error_mean<-list()
error_sd<-list()

# j= 9, 10, 13 are best

#divide data into testing and training
set.seed(123)
k<-5
monthly_flood_join2$group<-kfold(monthly_flood_join2,k)

#for each set of predictor variables
for(j in 1:length(prd_var)){
dat_brt<-monthly_flood_join2%>%
  #filter(!is.na(NDVI_avg_3lead))%>%
  dplyr::select(resp_var,"logger","group","year","month",all_of(prd_var[[j]]))%>%
  ungroup()%>%
  as.data.frame()


for(i in 1:k){
  #divide into testing and training
  dat_train<-dat_brt[dat_brt$group!=i,]%>%dplyr::select(-group,-logger,-year)
  
  dat_test<-dat_brt[dat_brt$group==i,]%>%dplyr::select(-group,-logger,-year)
  
  
  # 2. determine optimal number of trees
  #---------------------------------------------
  set.seed(123)
  #First for nest presence
  # typically want at least 1000 trees, so decrease learning rate if you get less
  brt<-gbm.step(data=dat_train, gbm.x = c(prd_var[[j]],"month"), gbm.y=resp_var, 
                     family = "gaussian",
                     tree.complexity = 2,
                     learning.rate=0.01)# default bag fraction is 0.75
  #start at lr of 0.05, decrease until optimal trees hits 1000
  if(length(brt)==0){
    brt<-gbm.step(data=dat_train, gbm.x = c(prd_var[[j]],"month"), gbm.y=resp_var, 
                       family = "gaussian",
                       tree.complexity = 5,
                       learning.rate=0.005)
  }
  if(length(brt)!=0){
    if(brt$gbm.call$best.trees<1000){
      brt<-gbm.step(data=dat_train, gbm.x = c(prd_var[[j]],"month"), gbm.y=resp_var, 
                    family = "gaussian",
                    tree.complexity = 5,
                    learning.rate=0.005)
    }
  }
  if(length(brt)==0){
    brt<-gbm.step(data=dat_train, gbm.x = c(prd_var[[j]],"month"), gbm.y=resp_var, 
                  family = "gaussian",
                  tree.complexity = 5,
                  learning.rate=0.001)
  }
  if(length(brt)!=0){
    if(brt$gbm.call$best.trees<1000){
      brt<-gbm.step(data=dat_train, gbm.x = c(prd_var[[j]],"month"), gbm.y=resp_var, 
                    family = "gaussian",
                    tree.complexity = 5,
                    learning.rate=0.001)
    }
  }

  

  
  # list the optimal number of trees and lr for the final models
  n.trees[i]<-brt$gbm.call$best.trees
  
  lrs[i]<-brt$gbm.call$learning.rate
  
  # 2. Variable contribution/importance
  #------------------------------------
  
  summary(brt)
  contrib[[i]]<-brt$contributions
  
  
  # 3. predict to testing data
  #--------------------------------------
  preds <- predict.gbm(brt, dat_test,
                            n.trees=brt$gbm.call$best.trees, type="response")
  
  
  
  # create df of test observations and predictions to evaluate model performance
  d.brt[[i]] <- data.frame(logger=dat_brt[dat_brt$group==i,]$logger,
                           year=dat_brt[dat_brt$group==i,]$year,
                           month=dat_brt[dat_brt$group==i,]$month,
                           obs=dat_test[[resp_var]], 
                           pred=preds)
  error[[i]]<-as.numeric(d.brt[[i]]%>%summarise(rmse=round(rmse(obs,pred),3)))
}



## Get RMSE for each model
error_mean[[j]]<-mean(unlist(error))
error_sd[[j]]<-round(sd(unlist(error)),3)

}
names(error_mean)<-mod_name_type
names(error_sd)<-mod_name_type

mod_performance<-data.frame(mod=mod_name_time,
              mean=unlist(error_mean),
              ul=unlist(error_mean)+unlist(error_sd),
              ll=unlist(error_mean)-unlist(error_sd))%>%
  mutate(mod = fct_reorder(mod, mean, .desc = T))%>%
  arrange(mean)%>%
  filter(!grepl("Global",mod))%>%
  mutate(flag=(mean-lag(mean))>=0.02)

mod_perf_veg<-mod_performance%>%
  filter(grepl("Vegetation",mod))%>%
  separate(
    col = mod,
    into = c("indicator", "period"),
    sep = " index "
  )%>%
  mutate(lead=factor(case_when(
           grepl("1",period)~1,
           grepl("2",period)~2,
           grepl("3",period)~3,
           grepl("4",period)~4,
           grepl("4",period)~5,
           grepl("annual",period)~0,
         ),levels=c(0:5)))


mod_perf_water<-mod_performance%>%
  filter(!grepl("Vegetation",mod))%>%
  separate(
    col = mod,
    into = c("indicator", "period"),
    sep = " % flooded \\("
  )%>%
  mutate(seasonal=ifelse(grepl("season",period), "Seasonal","Non-seasonal"),
         duration=factor(case_when(
           grepl("10",period)~"10 years",
           grepl("5",period)~"5 years",
           grepl("3",period)~"3 years",
           grepl("annual|^season",period)~"1 year",
           grepl("month",period)~"1 month"
         ),levels=c("1 month", "1 year", "3 years","5 years", "10 years")),
         indicator=ifelse(indicator=="Fisher","Optical","Radar"))



p_timewin<-ggplot(mod_perf_water%>%filter(seasonal=="Non-seasonal"&indicator=="Radar"), aes(x = duration, y = mean*100,group=indicator)) +
  geom_point(size = 3)+#, aes(color=indicator)) +
  geom_errorbar(aes(ymin = ll*100, ymax = ul*100),width=0.15)+#, color=indicator), width = 0.15) +
  theme_bw(base_size=20)+
  scale_y_continuous(limits = c(1,40))+
  labs(y="Difference between true and predicted % flooding\n(Average RMSE ± 1 standard deviation)", x= "Length of time window")+
  coord_flip()+
  theme(
    legend.position = "top",
    legend.direction = "horizontal",
    legend.title = element_text(size = 20),
    legend.text  = element_text(size = 20)
  )#+
  #facet_wrap(~seasonal, ncol=1, scales="free_y")
#on avg, best model misclassifies 4.5 days out of the month?
p_timewin
ggsave("R:/Emily F/Dissertation/02_ch_flood_risk_detection/Results/Figures/mod_rmse_comparison_timewindow_WItype_noseason.png",
       width=8,height=4,dpi=300,units = "in")

ggplot(mod_perf_veg%>%filter(lead!="NA"), aes(x = lead, y = mean*100)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = ll*100, ymax = ul*100), width = 0.15) +
  scale_y_continuous(limits = c(1,30))+
  theme_minimal(base_size=20)+
  labs(y="Difference between true and predicted % flooding\n(Average RMSE ± 1 standard deviation)",  x= "NDVI time lag (years)")+
  coord_flip()

ggsave("R:/Emily F/Dissertation/02_ch_flood_risk_detection/Results/Figures/mod_rmse_comparison_timewindow_vegetation.png",
       width=8,height=4,dpi=300,units = "in")


mod_performance2<-data.frame(mod=mod_name_type,
                            mean=unlist(error_mean),
                            ul=unlist(error_mean)+unlist(error_sd),
                            ll=unlist(error_mean)-unlist(error_sd))%>%
  mutate(mod = fct_reorder(mod, mean, .desc = T))%>%
  arrange(mean)


ggplot(mod_performance2%>%filter(!grepl("Fisher",mod)), aes(x = mod, y = mean*100)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = ll*100, ymax = ul*100), width = 0.15) +
  scale_y_continuous(limits = c(1,30))+
  theme_minimal(base_size=20)+
  labs(y="Difference between true and predicted % flooding\n(Average RMSE ± 1 standard deviation)",  x= "Remotely sensed model")+
  coord_flip()

ggsave("R:/Emily F/Dissertation/02_ch_flood_risk_detection/Results/Figures/mod_rmse_comparison.png",
       width=10,height=6,dpi=300,units = "in")

## Variable Importance (for the best modeling method)
#-----------------------------------------------------------------------------------

var_p<-left_join(contrib[[1]],contrib[[2]],by="var")%>%
  left_join(contrib[[3]],by="var")%>%
  left_join(contrib[[4]], by="var")%>%
  left_join(contrib[[5]],by="var")%>%
  pivot_longer(cols = -1,names_to = "fold",values_to = "importance")%>%
  mutate(
  var=gsub("`","",var),
  var=case_when(
    grepl("NDVI",var)~"Vegetation\n(2 year lead)",
    grepl("elevation",var)~"Elevation",
    grepl("flood",var)~"VH percent flooded\n(5 year window)",
    grepl("month",var)~"Month"
  )
  )%>%
  filter(var!="Month")


ggerrorplot(var_p, x = "var", y = "importance", 
                desc_stat = "mean_sd", 
                palette=c("black","darkgrey"),
                add = "jitter", 
                error.plot="pointrange",
                add.params = list(alpha=0.3),
                ggtheme = theme_bw(base_size = 20)
)+
  #coord_flip()+
  labs(y="Percent predictive power",x="Covariates")



ggsave("R:/Emily F/Dissertation/02_ch_flood_risk_detection/Results/Figures/var_importance_flood_frq_brt.png",
       width=7,height=4,dpi=300,units = "in")


#write.csv(eval.tab,"R:/Emily F/Dissertation/01_ch_nest_modeling/Results/Tables/model_evaluation_table_all_locs_02_25_26.csv", row.names = F)


## is % monthly flooding changing over time at sites? not much data to see
mod<-glmer(pct_flood~year+(1|site)+(1|month),data=logger_monthly_flood,family=gaussian(link="identity"))

summary(mod)
plot(mod)

test<-filter(logger_monthly_flood,grepl("BB|SC|GMM|Salt Meadow|Caum|CRBM|Bass Creek|Accabonac|WQK",site))%>%
  group_by(site,logger,month)%>%
  mutate(n=n())%>%
  ungroup()%>%
  filter(n>1)
plot_dat<-test%>%
  group_by(site,month,year)%>%
  summarise(pct_flood_mean=mean(pct_flood,na.rm=T))
ggplot(data=plot_dat,aes(x=month,y=pct_flood_mean,group=as.factor(year)))+
  geom_line(aes(color=as.factor(year)))+
  scale_color_viridis_d()+
  facet_wrap(~site)


#map of loggers
logger_map<-log_locs%>%
  filter(logger%in%logger_dat4$logger)
logger_map2<-logger_dat4%>%
  group_by(site,logger)%>%
  summarise(n=length(unique(paste0(year(datetime),"_",month))),
            last_year=max(unique(year(datetime))))%>%
  ungroup()
logger_map2<- left_join(logger_map,logger_map2,by=c("site","logger"))
states<-st_read(paste0("R:/Emily F/Misc_Data/Geographies/cb_2018_us_state_500k.shp"))%>%
  filter(NAME%in%c("Connecticut","Maine","New Hampshire","Massachusetts","Rhode Island","New York","Delaware","New Jersey","Maryland","Virginia","Vermont","Pennsylvania"))%>%
  st_transform(st_crs(logger_map))


ggplot()+
  geom_sf(data=states,fill="gray90",color="gray65")+
  geom_sf(data=logger_map2,aes(fill=n),shape=21,size=4,color="black")+
  scale_fill_viridis()+
  labs(fill="Number of months\nmonitored")+
  coord_sf(crs=st_crs(logger_map2), xlim = st_bbox(logger_map2)[c(1,3)]+0.2, ylim = st_bbox(logger_map2)[c(2,4)]-0.2)+
  guides(
    fill = guide_colourbar(
      title.position = "top",
      title.theme = element_text(
        margin = margin(b = 10)   # add space *below* the title
      ),
      barwidth = unit(0.5, "cm"),   # increase horizontal spacing
      barheight = unit(4, "cm"),  # adjust thickness
      ticks = TRUE
    ))+
  theme(panel.grid.major = element_line(color = "gray85", linetype = "dashed",size = 0.5),
        panel.background = element_rect(fill = "gray100"),
        legend.text = element_text(size = 20),
        legend.title = element_text(size = 23),
        legend.position = c(0.85, 0.25),
        legend.background = element_rect(fill = "white", color = "gray70"),
        legend.key = element_rect(fill = "white"),
        #legend.direction = "horizontal",
        legend.key.width = unit(1, "cm")
  )
ggsave("R:/Emily F/Dissertation/02_ch_flood_risk_detection/Results/Figures/logger_locations.jpeg",width = 8,height = 8,dpi = "retina")  


#Predict monthly flood patterns using best/simplest model
set.seed(123)
dat_brt<-monthly_flood_join2%>%dplyr::select(resp_var,"logger","year","month",all_of(prd_var[[11]]))%>%#3 or 36
  ungroup()%>%
  filter(!is.na(NDVI_avg_2lead))%>%
  as.data.frame()

  
  # determine optimal number of trees
  #---------------------------------------------
  set.seed(123)
  #First for nest presence
  # typically want at least 1000 trees, so decrease learning rate if you get less
  brt<-gbm.step(data=dat_brt, gbm.x = c(prd_var[[11]],"month"), gbm.y=resp_var, 
                family = "gaussian",
                tree.complexity = 2,
                learning.rate=0.05)# lr of 0.1 was too small. default bag fraction is 0.75
  
  # list the optimal number of trees and lr for the final models
brt$gbm.call$best.trees #1950
  
brt$gbm.call$learning.rate #0.05

# get model parameters and save to file
save(brt,file=paste0(Dir,"/Outputs/ndvi_elevation_flood_mod.RDS"))
  


# create df of test observations and predictions to evaluate model performance
  preds.final <- predict.gbm(brt, dat_brt,
                            n.trees=brt$gbm.call$best.trees, type="response")

  brt.predict <- data.frame(logger=dat_brt$logger,
                                 month=dat_brt$month,
                                 year=dat_brt$year,
                                 ndvi=dat_brt$NDVI_avg,
                                 elevation=dat_brt$elevation,
                                 obs=dat_brt$pct_flood, 
                                 pred=preds.final)
  

  rmse(brt.predict$obs,brt.predict$pred)*100 #10.4 was the final error
  
  
  
# how does accuracy vary across sites?
  lis.predict<-brt.predict%>%
    filter(grepl("BB|SC|GMM|Salt Meadow|Caum|CRBM|Bass Creek|Accabonac|WQK",logger))%>%
    left_join(logger_dat4%>%distinct(site,logger),by="logger")%>%
    group_by(site)%>%
      summarise(rmse=round(rmse(obs,pred)*100,3))
mean(lis.predict$rmse)   

rmse_site<-brt.predict%>%
  left_join(logger_dat4%>%distinct(site,logger),by="logger")%>%
  left_join(log_locs2,by="logger")%>%
  group_by(site)%>%
  summarise(rmse=round(rmse(obs,pred)*100,3),
            ndvi=max(ndvi),#highest avg growing season ndvi across loggers at the site
            lat=mean(lat),
            elevation=mean(elevation))
# how does it vary by vegetation at the site? latitude? elevation? 
# seems like monthly flooding frequencies are harder to predict at higher elevation sites with more vegetation
ggplot(rmse_site, aes(x=ndvi,y=rmse))+# higher error at sites with moderate NDVI
  geom_point(aes(color=lat))
ggplot(rmse_site, aes(x=lat,y=rmse))+# higher error at sites at higher latitudes
  geom_point()
ggplot(rmse_site, aes(x=elevation,y=rmse))+# higher error at higher elevation sites, also tend to be at higher lats
  geom_point(aes(color=lat))

ggplot(rmse_site, aes(x=elevation,y=rmse))+# higher error at higher elevation sites, also tend to be at higher lats
  geom_point(aes(color=ndvi))

#how does it vary by month? year?
rmse_month<-brt.predict%>%
  group_by(month)%>%
  summarise(rmse=round(rmse(obs,pred)*100,3))
rmse_year<-brt.predict%>%
  group_by(year)%>%
  summarise(rmse=round(rmse(obs,pred)*100,3))

ggplot(rmse_year,aes(x=year,y=rmse))+
  geom_point()

