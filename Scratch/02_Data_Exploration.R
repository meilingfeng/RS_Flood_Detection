
# Visual Analysis

#Here, we will summarize the distribution of spectral band surface reflectance and water indicator values in each nest location's time series. Flood-failed nests have been shown to experience higher average tide heights and flooding frequencies than successful nests (Bayard and Elphick), so we will calculate the mean, or baseline conditions of each time series to estimate the average flood exposure at a particular nest location. Nest flooding has also been predicted using maximum high tide and extremity of rare flooding events (Ruskin et al. 2017) so we will also summarize each time series by its maximum and minimum values to estimate the magnitude of extreme events experienced at each nest location. Minimum values should capture the highest severity flooding events based on surface reflectance, while these events are captured by the maximum values for water indicators.



## How do the distributions of mean values and variances in the time series of band surface relfectance and water indicator values at each nest location?
#--------------------------------------------------------------------------------------

### Discrete Nest Fate Variables

# Nest-Resolution
#-------------------------------------------------------------------------
nest_avgs<-nests_bands_fates%>%
  mutate(flooded_prop=ifelse(flooded_prop>1,1,flooded_prop))%>%
  group_by(nest_id,site,year,cell)%>%
  summarise(across(c(Blue:SWIR2,water:TCWet), mean, na.rm=T),
            across(c(flooded_fate_char,flooded_fate,flooded_prop),first))
nest_sd<-nests_bands_fates%>%
  mutate(flooded_prop=ifelse(flooded_prop>1,1,flooded_prop))%>%
  group_by(nest_id,site,year,cell)%>%
  summarise(across(c(Blue:SWIR2,water:TCWet), var, na.rm=T),
            across(c(flooded_fate_char,flooded_fate,flooded_prop),first))
nest_min<-nests_bands_fates%>%
  mutate(flooded_prop=ifelse(flooded_prop>1,1,flooded_prop))%>%
  group_by(nest_id,site,year,cell)%>%
  summarise(across(c(Blue:SWIR2,water:TCWet), min, na.rm=T),
            across(c(flooded_fate_char,flooded_fate,flooded_prop),first))
nest_max<-nests_bands_fates%>%
  mutate(flooded_prop=ifelse(flooded_prop>1,1,flooded_prop))%>%
  group_by(nest_id,site,year,cell)%>%
  summarise(across(c(Blue:SWIR2,water:TCWet), max, na.rm=T),
            across(c(flooded_fate_char,flooded_fate,flooded_prop),first))

#how does the band average value vary between fates?
avg_sr<-ggplot(pivot_longer(nest_avgs,cols = c("Blue":"SWIR2"),names_to = "Band",values_to = "SR"), aes(x=SR, group=flooded_fate_char, fill=flooded_fate_char)) +
    geom_density(adjust=1.5, alpha=.4)+
    theme_classic()+
  facet_wrap(~Band, scales = "free")+
  labs(fill="Nest Fate",x="Mean of Breeding Season Time Series",y="Density of Nest Locations")
#how does the band variance vary between fates?
var_sr<-ggplot(pivot_longer(nest_sd,cols = c("Blue":"SWIR2"),names_to = "Band",values_to = "SR"), aes(x=SR,group=flooded_fate_char,fill=flooded_fate_char)) +
    geom_density(adjust=1.5, alpha=.4)+
    theme_classic()+
  facet_wrap(~Band, scales = "free")+
  labs(fill="Nest Fate",x="Variance of Breeding Season Time Series",y="Density of Nest Locations")
#how does the band minimum vary between fates?
min_sr<-ggplot(pivot_longer(nest_min,cols = c("Blue":"SWIR2"),names_to = "Band",values_to = "SR"), aes(x=SR,group=flooded_fate_char,fill=flooded_fate_char)) +
    geom_density(adjust=1.5, alpha=.4)+
    theme_classic()+
  facet_wrap(~Band, scales = "free")+
  labs(fill="Nest Fate",x="Minimum of Breeding Season Time Series",y="Density of Nest Locations")

#how does the wet index avg value vary between fates
avg_wi<-ggplot(pivot_longer(nest_avgs,cols = c("water","NDWI","FLATS","TCWet"),names_to = "Index",values_to = "Value"), aes(x=Value,group=flooded_fate_char,fill=flooded_fate_char)) +
    geom_density(adjust=1.5, alpha=.4)+
    theme_classic()+
  facet_wrap(~Index, scales = "free")+
  labs(fill="Nest Fate",x="Mean of Breeding Season Time Series",y="Density of Nest Locations")
#how does the wet index variance vary between fates
var_wi<-ggplot(pivot_longer(nest_sd,cols = c("water","NDWI","FLATS","TCWet"),names_to = "Index",values_to = "Value"), aes(x=Value,group=flooded_fate_char,fill=flooded_fate_char)) +
    geom_density(adjust=1.5, alpha=.4)+
    theme_classic()+
  facet_wrap(~Index, scales = "free")+
  labs(fill="Nest Fate",x="Variance of Breeding Season Time Series",y="Density of Nest Locations")
#how does the wet index max vary between fates
max_wi<-ggplot(pivot_longer(nest_max,cols = c("water","NDWI","FLATS","TCWet"),names_to = "Index",values_to = "Value"), aes(x=Value,group=flooded_fate_char,fill=flooded_fate_char)) +
    geom_density(adjust=1.5, alpha=.4)+
    theme_classic()+
  facet_wrap(~Index, scales = "free")+
  labs(fill="Nest Fate",x="Maximum of Breeding Season Time Series",y="Density of Nest Locations")

#write all plots to file
#((p1+p2+plot_layout(axis_titles="collect"))/(p3+p4+plot_layout(axis_titles="collect")))+plot_layout(guides = "collect")
#ggsave(filename = paste0(outDir,"Figures/FloodedFate_Mean_Var_Distrib.jpeg"), width = 12, height=7, dpi = "retina")

#write individual plots to file
avg_sr
ggsave(filename = paste0(outDir,"Figures/Nest_SR_Mean_Distrib.jpeg"), width = 8, height=5, dpi = "retina")
var_sr
ggsave(filename = paste0(outDir,"Figures/Nest_SR_Var_Distrib.jpeg"), width = 9, height=5, dpi = "retina")
min_sr
ggsave(filename = paste0(outDir,"Figures/Nest_SR_Min_Distrib.jpeg"), width = 8, height=5, dpi = "retina")
avg_wi
ggsave(filename = paste0(outDir,"Figures/Nest_WI_Mean_Distrib.jpeg"), width = 8, height=5, dpi = "retina")
var_wi
ggsave(filename = paste0(outDir,"Figures/Nest_WI_Var_Distrib.jpeg"), width = 9, height=5, dpi = "retina")
max_wi
ggsave(filename = paste0(outDir,"Figures/Nest_WI_Max_Distrib.jpeg"), width = 8, height=5, dpi = "retina")





#### Continuous Nest Fate Variables

# nest resolution
#----------------------------------------------------------------------------------------
avg_sr_c<-ggplot(pivot_longer(nest_avgs,cols = c("Blue":"SWIR2"),names_to = "Band",values_to = "SR"),aes(x=flooded_prop,y=SR))+#flooded_fate
  geom_point()+
  geom_smooth(method = "glm", se = T)+
  theme_classic()+
  facet_wrap(~Band, scales = "free")+
  labs(y="Mean of Breeding Season Time Series",x="Proportion Nest Contents Flooded")
var_sr_c<-ggplot(pivot_longer(nest_sd,cols = c("Blue":"SWIR2"),names_to = "Band",values_to = "SR"),aes(x=flooded_prop,y=SR))+#flooded_fate
  geom_point()+
  geom_smooth(method = "glm", se = T)+
  theme_classic()+
  facet_wrap(~Band, scales = "free")+
  labs(y="Variance of Breeding Season Time Series",x="Proportion Nest Contents Flooded")
min_sr_c<-ggplot(pivot_longer(nest_min,cols = c("Blue":"SWIR2"),names_to = "Band",values_to = "SR"),aes(x=flooded_prop,y=SR))+#flooded_fate
  geom_point()+
  geom_smooth(method = "glm", se = T)+
  theme_classic()+
  facet_wrap(~Band, scales = "free")+
  labs(y="Minimum of Breeding Season Time Series",x="Proportion Nest Contents Flooded")

avg_wi_c<-ggplot(pivot_longer(nest_avgs,cols = c("water","NDWI","FLATS","TCWet"),names_to = "Index",values_to = "Value"),aes(x=flooded_prop,y=Value))+#flooded_fate
  geom_point()+
  geom_smooth(method = "glm", se = T)+
  theme_classic()+
  facet_wrap(~Index, scales = "free")+
  labs(y="Mean of Breeding Season Time Series",x="Proportion Nest Contents Flooded")
var_wi_c<-ggplot(pivot_longer(nest_sd,cols = c("water","NDWI","FLATS","TCWet"),names_to = "Index",values_to = "Value"),aes(x=flooded_prop,y=Value))+#flooded_fate
  geom_point()+
  geom_smooth(method = "glm", se = T)+
  theme_classic()+
  facet_wrap(~Index, scales = "free")+
  labs(y="Variance of Breeding Season Time Series0",x="Proportion Nest Contents Flooded")
max_wi_c<-ggplot(pivot_longer(nest_max,cols = c("water","NDWI","FLATS","TCWet"),names_to = "Index",values_to = "Value"),aes(x=flooded_prop,y=Value))+#flooded_fate
  geom_point()+
  geom_smooth(method = "glm", se = T)+
  theme_classic()+
  facet_wrap(~Index, scales = "free")+
  labs(y="Maximum of Breeding Season Time Series",x="Proportion Nest Contents Flooded")

#write all plots to file
#((s2+s1+plot_layout(axis_titles = "collect"))/(s4+s3+plot_layout(axis_titles = "collect")))
#ggsave(filename = paste0(outDir,"Figures/NestPropFlood_Mean_Var_Distrib.jpeg"), width = 12, height=7, dpi = "retina")

#write individual plots to file
avg_sr_c
ggsave(filename = paste0(outDir,"Figures/Nest_SR_Mean_scatter.jpeg"), width = 8, height=5, dpi = "retina")
var_sr_c
ggsave(filename = paste0(outDir,"Figures/Nest_SR_Var_scatter.jpeg"), width = 9, height=5, dpi = "retina")
min_sr_c
ggsave(filename = paste0(outDir,"Figures/Nest_SR_Min_scatter.jpeg"), width = 8, height=5, dpi = "retina")
avg_wi_c
ggsave(filename = paste0(outDir,"Figures/Nest_WI_Mean_scatter.jpeg"), width = 8, height=5, dpi = "retina")
var_wi_c
ggsave(filename = paste0(outDir,"Figures/Nest_WI_Var_scatter.jpeg"), width = 9, height=5, dpi = "retina")
max_wi_c
ggsave(filename = paste0(outDir,"Figures/Nest_WI_Max_scatter.jpeg"), width = 8, height=5, dpi = "retina")




## visualize time series for each band and water index for successful and unsuccessful nests
#---------------------------------------------------------------------------------------------------

# Nest resolution
success<-nests_bands_fates%>%
  filter(flooded_fate==1)%>%
  group_by(Date,nest_id)%>%
  summarise_at(vars(Blue:TCWet), mean, na.rm=T)%>%
  pivot_longer(cols = c("Blue":"TCWet"),names_to = "Band",values_to = "SR")%>%
  mutate(doy=yday(Date))
failed<-nests_bands_fates%>%
  filter(flooded_fate==0)%>%
  group_by(Date,nest_id)%>%
  summarise_at(vars(Blue:TCWet), mean, na.rm=T)%>%
  pivot_longer(cols = c("Blue":"TCWet"),names_to = "Band",values_to = "SR")%>%
  mutate(doy=yday(Date))


ts1<-ggplot()+
  geom_line(data=failed%>%filter(Band%in%c("water","TCWet","NDWI","FLATS")), aes(x=doy,y=SR,group=nest_id,color="Flood-Failed"))+
  geom_line(data=success%>%filter(Band%in%c("water","TCWet","NDWI","FLATS")),aes(x=doy,y=SR,group=nest_id,color="Successful"))+
  theme_bw(base_size = 12)+
  labs(x="Day of Year",y="Index Value",color="Nest Fate")+
  facet_wrap(~Band)
ts2<-ggplot()+
  geom_line(data=failed%>%filter(Band%in%c("Red","Green","Blue","NIR","SWIR1","SWIR2")), aes(x=doy,y=SR,group=nest_id,color="Flood-Failed"))+
  geom_line(data=success%>%filter(Band%in%c("Red","Green","Blue","NIR","SWIR1","SWIR2")),aes(x=doy,y=SR,group=nest_id,color="Successful"))+
  theme_bw(base_size = 12)+
  labs(x="Day of Year",y="Surface Reflectance",color="Nest Fate")+
  facet_wrap(~Band)

ts1+ts2+plot_layout(guides="collect",axis_titles = "collect")
ggsave(filename = paste0(outDir,"Figures/NestFloodFailed_TS.jpeg"), width = 12, height=5, dpi = "retina")

ts1
ggsave(filename = paste0(outDir,"Figures/Nests_WI_TS.jpeg"), width = 8, height=5, dpi = "retina")

ts2
ggsave(filename = paste0(outDir,"Figures/Nests_SR_TS.jpeg"), width = 8, height=5, dpi = "retina")

ggplot()+
  geom_line(data=failed%>%filter(Band%in%c("water")&nest_id=="HM15SALS508"), aes(x=month,y=SR,group=nest_id,color="Flood-Failed"))




## Visualize spectral distributions between successful and unsuccessful nests
#-------------------------------------------------------------------------------------------

upper.95.ci<-function(col){
  mean(col,na.rm=T)+(1.96*(sd(col,na.rm=T)/(sqrt(length(col)))))
}
lower.95.ci<-function(col){
  mean(col,na.rm=T)-(1.96*(sd(col,na.rm=T)/(sqrt(length(col)))))
}
mean.narm<-function(col){
  mean(col,na.rm=T)
}

#Nest resolution

#No noticeable difference in spectral distribution of successful/unsuccessful nests
success_band_sum<-nests_bands_fates%>%
  group_by(flooded_fate_char)%>%
  summarise(across(Blue:SWIR2, list(mean=mean,uc= upper.95.ci, lc=lower.95.ci)))%>%
  ungroup()%>%
  pivot_longer(cols = 2:ncol(.),names_to = c("Band","Stat"),names_sep = "_",values_to = "Value")%>%
  pivot_wider(names_from = "Stat",values_from = "Value")%>%
  mutate(Band=factor(Band,levels=c("Blue","Green","Red","NIR","SWIR1","SWIR2")))

sd1<-ggplot(data=success_band_sum,aes(x=Band,y=mean,group=flooded_fate_char))+
  geom_ribbon(aes(ymin=lc,ymax=uc,fill=flooded_fate_char),alpha=0.3)+
  geom_line(aes(color=flooded_fate_char))+
  theme_bw(base_size=12)+
  labs(x="Spectral Band (Wavelength)",y="Average Surface Refectance 2013-2020",fill="Nest Fate",color="Nest Fate")

# Slightly lower reflectance in the SWIR bands for flood-failed nests.
flood_band_sum<-nests_bands_fates%>%
  group_by(flooded_fate_char)%>%
  summarise(across(Blue:SWIR2, list(mean=mean,uc= upper.95.ci, lc=lower.95.ci)))%>%
  ungroup()%>%
  pivot_longer(cols = 2:ncol(.),names_to = c("Band","Stat"),names_sep = "_",values_to = "Value")%>%
  pivot_wider(names_from = "Stat",values_from = "Value")%>%
  mutate(Band=factor(Band,levels=c("Blue","Green","Red","NIR","SWIR1","SWIR2")))

sd2<-ggplot(data=flood_band_sum,aes(x=Band,y=mean,group=flooded_fate_char))+
  geom_ribbon(aes(ymin=lc,ymax=uc,fill=flooded_fate_char),alpha=0.3)+
  geom_line(aes(color=flooded_fate_char))+
  theme_bw(base_size=12)+
  labs(x="Spectral Band (Wavelength)",y="Average Surface Refectance 2013-2020",fill="Nest Fate",color="Nest Fate")

sd1+sd2+plot_layout(axis_titles = "collect")
sd1
ggsave(filename = paste0(outDir,"Figures/FloodedNest_Spectral_Distributions.jpeg"), width = 7, height=4, dpi = "retina")

