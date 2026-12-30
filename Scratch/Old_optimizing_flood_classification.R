
# for each indicator, get the range, get the intervals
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



#list the different thresholds for defining logger flooding (1-10 cm)
dep_vars<-names(dat_cor)[grepl("inund",names(dat_cor))]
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


# last, calculate the classification accuracy for each model to test if the different parameters affect accuracy
hls_results <- hls_models %>%
  mutate(
    pred = map(model, ~ predict(.x, type = "response")),
    auc = map2_dbl(dep, pred, ~ round(auc(hls_cor[[.x]], .y),3)),
    pcc= map2_dbl(dep,pred, function(x,y){
      z<-data.frame(id=1:length(hls_cor[[x]]), obs=hls_cor[[x]], pred=y)
      # get optimal threshold for Maximizing percent correctly classified
      thr<-optimal.thresholds(z,opt.methods = c("MaxPCC"))
      accu<-presence.absence.accuracy(z,threshold = unlist(thr[,2]))
      accu[, -c(1, 2)] <- signif(accu[, -c(1, 2)], digits = 3)
      return(accu[["PCC"]])
    })
  ) %>%
  dplyr::select(dep, indep, threshold, pcc,auc)%>%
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
    auc = map2_dbl(dep, pred, ~ round(auc(sar_cor[[.x]], .y),3)),
    pcc=map2_dbl(dep,pred, function(x,y){
      z<-data.frame(id=1:length(sar_cor[[x]]), obs=sar_cor[[x]], pred=y)
      # get optimal threshold for Maximizing percent correctly classified
      thr<-optimal.thresholds(z,opt.methods = c("MaxPCC"))
      accu<-presence.absence.accuracy(z,threshold = unlist(thr[,2]))
      accu[, -c(1, 2)] <- signif(accu[, -c(1, 2)], digits = 3)
      return(accu[["PCC"]])
    })
  ) %>%
  dplyr::select(dep, indep, threshold, pcc,auc)%>%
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
    indep=="FLATS"~"FLATS",
    indep=="NDWImcf"~"McFeeter",
    indep=="NDWIxu"~"Xu",
    indep=="WIfisher"~"Fisher",
    indep=="TCWet"~"Tasseled cap",
    indep=="VV"~"VV",
    indep=="VH"~"VH",
  ),levels=c(
    "FLATS", "McFeeter","Xu","Tasseled cap", "Fisher","VH", "VV"
  )))
#plot results to see the effects of each parameter on RS water indicator accuracy
sar_plot<-ggplot(results2%>%
                   filter(indep%in%c("VH","VV")),
                 aes(threshold, flooded_def_cm)) +                           
  geom_tile(aes(fill = auc))+
  facet_wrap(~indep,scales="free_x",nrow=1)+
  viridis::scale_fill_viridis(limits=c(0.5,0.7))+
  labs(x="Index flooding threshold",y="Logger flooding threshold (cm)", fill="Area under the curve\n(AUC)",title="Radar indices")+
  theme_bw(base_size=18)+
  guides(
    fill = guide_colourbar(
      barwidth = unit(8, "cm"),
      barheight = unit(0.8, "cm")
    )
  )+
  theme(
    legend.position = "top",
    legend.direction = "horizontal",
    legend.title = element_text(size = 18),
    legend.text  = element_text(size = 18)
  )

op_plot<-ggplot(results2%>%
                  filter(!indep%in%c("VH","VV")),
                aes(threshold, flooded_def_cm)) +                           
  geom_tile(aes(fill = auc))+
  facet_wrap(~indep,scales="free_x",nrow=1)+
  viridis::scale_fill_viridis(limits=c(0.5,0.7))+
  labs(x="Index flooding threshold",y="Logger flooding threshold (cm)", fill="Area under the curve\n(AUC)", title="Optical indices")+
  theme_bw(base_size=18)+
  guides(
    fill = guide_colourbar(
      barwidth = unit(8, "cm"),
      barheight = unit(0.8, "cm")
    )
  )+
  theme(
    legend.position = "top",
    legend.direction = "horizontal",
    legend.title = element_text(size = 18),
    legend.text  = element_text(size = 18)
  )
sar_plot+op_plot+
  plot_layout(
    axis_titles = "collect",
    widths=c(2,5),
    guides="collect")&theme(legend.position="bottom")

ggsave("R:/Emily F/Dissertation/02_ch_flood_risk_detection/Results/Figures/threshold_WIind_AUC_comparison.png",
       width=13,height=5,dpi=300,units = "in")


#using a higher threshold of ground truthed flooding improves prediction the most 
#   (use min of 10 cm/~4 inches of water on the marsh to count as flooded)
# type of RS flood indicator has some affect on accuracy
#   (FLATs, NDWIxu, NDWImcf, and WFisher are best, drop TCwet and NDVI)
# threshold sensitivity varies by flood indicator, but typically 1 threshold optimizes, espcially for NDWI and Wfisher.
# Select the threshold that minimizes RMSE for each RS indicator
results3<-results2%>%
  group_by(indep, flooded_def_cm)%>%
  filter(auc==max(auc))%>%
  dplyr::select(indep,flooded_def_cm,threshold)%>%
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
