
library(tidyverse)
library(patchwork)
library(caret)#for RMSE calculation
library(ggpubr)

## 1. Set up ------------------
Dir<-"D:/Dissertation/02_ch_flood_risk_detection/"


monthly_flood_dat_with_est<-read.csv(paste0(Dir,"Derived Data/Monthly_flood_patterns/monthly_flood_patterns_log_and_preds_15.csv"))

monthly_flood_dat_with_est2<-monthly_flood_dat_with_est%>%
  #rename so all columns follow the same naming pattern for pivoting below
  rename(mean_frequency_allSat=mean_freq_allSat, upper_frequency_allSat=upper_freq_allSat, lower_frequency_allSat=lower_freq_allSat,
         n_images_frequency_hls = n_images_hls,n_images_frequency_sent = n_images_sent,n_images_frequency_pal = n_images_pal,
         n_images_frequency_allSat = n_images_allSat,n_images_frequency_station = n_images_station)%>%
  mutate(
    # get length of uncertainty range
    uncertainty_frequency_hls=upper_frequency_hls-lower_frequency_hls,
    uncertainty_frequency_sent=upper_frequency_sent-lower_frequency_sent,
    uncertainty_frequency_pal=upper_frequency_pal-lower_frequency_pal,
    uncertainty_frequency_allSat=upper_frequency_allSat-lower_frequency_allSat,
    uncertainty_frequency_station=upper_frequency_station-lower_frequency_station,
    uncertainty_max_depth_hls=upper_max_depth_hls-lower_max_depth_hls,
    uncertainty_max_depth_sent=upper_max_depth_sent-lower_max_depth_sent,
    uncertainty_max_depth_pal=upper_max_depth_pal-lower_max_depth_pal,
    uncertainty_max_depth_allSat=upper_max_depth_allSat-lower_max_depth_allSat,
    uncertainty_max_depth_station=upper_max_depth_station-lower_max_depth_station,
    # rename n images columns for pivoting below
    n_images_max_depth_hls = n_images_frequency_hls,
    n_images_max_depth_sent = n_images_frequency_sent,   
    n_images_max_depth_pal = n_images_frequency_pal,
    n_images_max_depth_allSat = n_images_frequency_allSat,
    n_images_max_depth_station = n_images_frequency_station)

## 2. calculate overall RMSE and MAE for each data source -------------------

overall_accuracy<-monthly_flood_dat_with_est2%>%
  summarise(
    rmse_frequency_hls=round(caret::RMSE(pred=(mean_frequency_hls),obs=(flood_freq_tide),na.rm = T)),
    mae_frequency_hls=round(mean(abs(mean_frequency_hls-flood_freq_tide),na.rm=T)),
    r2_frequency_hls=round(summary(lm(flood_freq_tide ~ mean_frequency_hls, data = monthly_flood_dat_with_est2))$adj.r.squared,2),
    rmse_frequency_sent=round(caret::RMSE(pred=(mean_frequency_sent),obs=(flood_freq_tide),na.rm = T)),
    mae_frequency_sent=round(mean(abs(mean_frequency_sent-flood_freq_tide),na.rm=T)),
    r2_frequency_sent=round(summary(lm(flood_freq_tide ~ mean_frequency_sent, data = monthly_flood_dat_with_est2))$adj.r.squared,2),
    rmse_frequency_pal=round(caret::RMSE(pred=(mean_frequency_pal),obs=(flood_freq_tide),na.rm = T)),
    mae_frequency_pal=round(mean(abs(mean_frequency_pal-flood_freq_tide),na.rm=T)),
    r2_frequency_pal=round(summary(lm(flood_freq_tide ~ mean_frequency_pal, data = monthly_flood_dat_with_est2))$adj.r.squared,2),
    rmse_frequency_allSat=round(caret::RMSE(pred=(mean_frequency_allSat),obs=(flood_freq_tide),na.rm = T)),
    mae_frequency_allSat=round(mean(abs(mean_frequency_allSat-flood_freq_tide),na.rm=T)),
    r2_frequency_allSat=round(summary(lm(flood_freq_tide ~ mean_frequency_allSat, data = monthly_flood_dat_with_est2))$adj.r.squared,2),
    rmse_frequency_station=round(caret::RMSE(pred=(mean_frequency_station),obs=(flood_freq_tide),na.rm = T)),
    mae_frequency_station=round(mean(abs(mean_frequency_station-flood_freq_tide),na.rm=T)),
    r2_frequency_station=round(summary(lm(flood_freq_tide ~ mean_frequency_station, data = monthly_flood_dat_with_est2))$adj.r.squared,2),
    rmse_max_depth_hls=round(caret::RMSE(pred=(mean_max_depth_hls),obs=(max_depth_tide),na.rm = T)),
    mae_max_depth_hls=round(mean(abs(mean_max_depth_hls-max_depth_tide),na.rm=T)),
    r2_max_depth_hls=round(summary(lm(max_depth_tide ~ mean_max_depth_hls, data = monthly_flood_dat_with_est2))$adj.r.squared,2),
    rmse_max_depth_sent=round(caret::RMSE(pred=(mean_max_depth_sent),obs=(max_depth_tide),na.rm = T)),
    mae_max_depth_sent=round(mean(abs(mean_max_depth_sent-max_depth_tide),na.rm=T)),
    r2_max_depth_sent=round(summary(lm(max_depth_tide ~ mean_max_depth_sent, data = monthly_flood_dat_with_est2))$adj.r.squared,2),
    rmse_max_depth_pal=round(caret::RMSE(pred=(mean_max_depth_pal),obs=(max_depth_tide),na.rm = T)),
    mae_max_depth_pal=round(mean(abs(mean_max_depth_pal-max_depth_tide),na.rm=T)),
    r2_max_depth_pal=round(summary(lm(max_depth_tide ~ mean_max_depth_pal, data = monthly_flood_dat_with_est2))$adj.r.squared,2),
    rmse_max_depth_allSat=round(caret::RMSE(pred=(mean_max_depth_allSat),obs=(max_depth_tide),na.rm = T)),
    mae_max_depth_allSat=round(mean(abs(mean_max_depth_allSat-max_depth_tide),na.rm=T)),
    r2_max_depth_allSat=round(summary(lm(max_depth_tide ~ mean_max_depth_allSat, data = monthly_flood_dat_with_est2))$adj.r.squared,2),
    rmse_max_depth_station=round(caret::RMSE(pred=(mean_max_depth_station),obs=(max_depth_tide),na.rm = T)),
    mae_max_depth_station=round(mean(abs(mean_max_depth_station-max_depth_tide),na.rm=T)),
    r2_max_depth_station=round(summary(lm(max_depth_tide ~ mean_max_depth_station, data = monthly_flood_dat_with_est2))$adj.r.squared,2),
    n_periods_hls=sum(!is.na(mean_frequency_hls)),
    n_periods_sent=sum(!is.na(mean_frequency_sent)),
    n_periods_pal=sum(!is.na(mean_frequency_pal)),
    n_periods_station=sum(!is.na(mean_frequency_station)),
    n_periods_allSat=sum(!is.na(mean_frequency_allSat))
  )%>%
  pivot_longer(
    cols=everything(),
    names_to = c(".value","data_source"),
    names_pattern = ("(.*)_(hls|sent|pal|station|allSat)$")
  )
  

## 2. Plot overall accuracy for each data source -------------------
overall_freq_hls<-ggplot(monthly_flood_dat_with_est2,
       aes(x=flood_freq_tide,y=mean_frequency_hls))+
  geom_point()+
  geom_smooth(method="lm",se=F,color="red")+
  labs(x=NULL,
       y=NULL, 
       title=paste0("Optical imagery: R² = ",
                    overall_accuracy[overall_accuracy$data_source=="hls",]$r2_frequency,
                    ", RMSE = ", overall_accuracy[overall_accuracy$data_source=="hls",]$rmse_frequency,
                    ", MAE = ", overall_accuracy[overall_accuracy$data_source=="hls",]$mae_frequency)
       )+
  theme_bw(base_size = 14)+
  theme(
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )

overall_freq_pal<-ggplot(monthly_flood_dat_with_est2,
                    aes(x=flood_freq_tide,y=mean_frequency_pal))+
  geom_point()+
  geom_smooth(method="lm",se=F,color="red")+
  labs(x=NULL,
       y="Predicted", 
       title=paste0("L-band SAR imagery: R² = ",
                    overall_accuracy[overall_accuracy$data_source=="pal",]$r2_frequency,
                    ", RMSE = ", overall_accuracy[overall_accuracy$data_source=="pal",]$rmse_frequency,
                    ", MAE = ", overall_accuracy[overall_accuracy$data_source=="pal",]$mae_frequency)
  )+
  theme_bw(base_size = 14)+
  theme(
    axis.text.x  = element_text(size = 14),
    axis.title.y = element_text(size = 18),
    axis.text.y  = element_text(size = 14)
  )

overall_freq_sent<-ggplot(monthly_flood_dat_with_est2,
                    aes(x=flood_freq_tide,y=mean_frequency_sent))+
  geom_point()+
  geom_smooth(method="lm",se=F,color="red")+
  labs(x=NULL,
       y=NULL, 
       title=paste0("C-band SAR imagery: R² = ",
                    overall_accuracy[overall_accuracy$data_source=="sent",]$r2_frequency,
                    ", RMSE = ", overall_accuracy[overall_accuracy$data_source=="sent",]$rmse_frequency,
                    ", MAE = ", overall_accuracy[overall_accuracy$data_source=="sent",]$mae_frequency)
  )+
  theme_bw(base_size = 14)+
  theme(
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )

overall_freq_allSat<-ggplot(monthly_flood_dat_with_est2,
                    aes(x=flood_freq_tide,y=mean_frequency_allSat))+
  geom_point()+
  geom_smooth(method="lm",se=F,color="red")+
  labs(x=NULL,
       y=NULL, 
       title=paste0("All satellite imagery: R² = ",
                    overall_accuracy[overall_accuracy$data_source=="allSat",]$r2_frequency,
                    ", RMSE = ", overall_accuracy[overall_accuracy$data_source=="allSat",]$rmse_frequency,
                    ", MAE = ", overall_accuracy[overall_accuracy$data_source=="allSat",]$mae_frequency)
  )+
  theme_bw(base_size = 14)+
  theme(
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )

overall_freq_station<-ggplot(monthly_flood_dat_with_est2,
                    aes(x=flood_freq_tide,y=mean_frequency_station))+
  geom_point()+
  geom_smooth(method="lm",se=F,color="red")+
  labs(x="Observed",
       y=NULL, 
       title=paste0("Tide stations: R² = ",
                    overall_accuracy[overall_accuracy$data_source=="station",]$r2_frequency,
                    ", RMSE = ", overall_accuracy[overall_accuracy$data_source=="station",]$rmse_frequency,
                    ", MAE = ", overall_accuracy[overall_accuracy$data_source=="station",]$mae_frequency)
  )+
  theme_bw(base_size = 14)+
  theme(
    axis.title.x = element_text(size = 18),
    axis.text.x  = element_text(size = 14),
    axis.text.y = element_text(size=14)
  )


overall_depth_hls<-ggplot(monthly_flood_dat_with_est2,
                         aes(x=max_depth_tide,y=mean_max_depth_hls))+
  geom_point()+
  geom_smooth(method="lm",se=F,color="red")+
  ylim(c(0,max(monthly_flood_dat_with_est2$max_depth_tide)))+
  labs(x=NULL,
       y=NULL, 
       title=paste0("Optical imagery: R² = ",
                    overall_accuracy[overall_accuracy$data_source=="hls",]$r2_max_depth,
                    ", RMSE = ", overall_accuracy[overall_accuracy$data_source=="hls",]$rmse_max_depth,
                    ", MAE = ", overall_accuracy[overall_accuracy$data_source=="hls",]$mae_max_depth)
  )+
  theme_bw(base_size = 14)+
  theme(
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )

overall_depth_pal<-ggplot(monthly_flood_dat_with_est2,
                         aes(x=max_depth_tide,y=mean_max_depth_pal))+
  geom_point()+
  geom_smooth(method="lm",se=F,color="red")+
  ylim(c(0,max(monthly_flood_dat_with_est2$max_depth_tide)))+
  labs(x=NULL,
       y=NULL, 
       title=paste0("L-band SAR imagery: R² = ",
                    overall_accuracy[overall_accuracy$data_source=="pal",]$r2_max_depth,
                    ", RMSE = ", overall_accuracy[overall_accuracy$data_source=="pal",]$rmse_max_depth,
                    ", MAE = ", overall_accuracy[overall_accuracy$data_source=="pal",]$mae_max_depth)
  )+
  theme_bw(base_size = 14)+
  theme(
    axis.title.y = element_text(size = 18),
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )

overall_depth_sent<-ggplot(monthly_flood_dat_with_est2,
                          aes(x=max_depth_tide,y=mean_max_depth_sent))+
  geom_point()+
  geom_smooth(method="lm",se=F,color="red")+
  ylim(c(0,max(monthly_flood_dat_with_est2$max_depth_tide)))+
  labs(x=NULL,
       y=NULL, 
       title=paste0("C-band SAR imagery: R² = ",
                    overall_accuracy[overall_accuracy$data_source=="sent",]$r2_max_depth,
                    ", RMSE = ", overall_accuracy[overall_accuracy$data_source=="sent",]$rmse_max_depth,
                    ", MAE = ", overall_accuracy[overall_accuracy$data_source=="sent",]$mae_max_depth)
  )+
  theme_bw(base_size = 14)+
  theme(
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )

overall_depth_allSat<-ggplot(monthly_flood_dat_with_est2,
                            aes(x=max_depth_tide,y=mean_max_depth_allSat))+
  geom_point()+
  geom_smooth(method="lm",se=F,color="red")+
  ylim(c(0,max(monthly_flood_dat_with_est2$max_depth_tide)))+
  labs(x=NULL,
       y=NULL, 
       title=paste0("All satellite imagery: R² = ",
                    overall_accuracy[overall_accuracy$data_source=="allSat",]$r2_max_depth,
                    ", RMSE = ", overall_accuracy[overall_accuracy$data_source=="allSat",]$rmse_max_depth,
                    ", MAE = ", overall_accuracy[overall_accuracy$data_source=="allSat",]$mae_max_depth)
  )+
  theme_bw(base_size = 14)+
  theme(
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )

overall_depth_station<-ggplot(monthly_flood_dat_with_est2,
                             aes(x=max_depth_tide,y=mean_max_depth_station))+
  geom_point()+
  geom_smooth(method="lm",se=F,color="red")+
  ylim(c(0,max(monthly_flood_dat_with_est2$max_depth_tide)))+
  labs(x="Observed",
       y=NULL, 
       title=paste0("Tide stations: R² = ",
                    overall_accuracy[overall_accuracy$data_source=="station",]$r2_max_depth,
                    ", RMSE = ", overall_accuracy[overall_accuracy$data_source=="station",]$rmse_max_depth,
                    ", MAE = ", overall_accuracy[overall_accuracy$data_source=="station",]$mae_max_depth)
  )+
  theme_bw(base_size = 14)+
  theme(
    axis.title.x = element_text(size = 18),
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )



freq_title <- ggplot() +
  annotate("text", x = 0.5, y = 0.5,
           label = "Percent of time flooded",
           size = 8, fontface = "bold") +
  coord_cartesian(xlim = c(0.3, 0.7), ylim = c(0.3, 0.7), expand = FALSE) +
  theme_void() +
  theme(
    plot.margin = margin(0, 0, 0, 0)
  )

depth_title <- ggplot() +
  annotate("text", x = 0.5, y = 0.5,
           label = "Maximum flood depth (cm)",
           size = 8, fontface = "bold") +
  coord_cartesian(xlim = c(0.3, 0.7), ylim = c(0.3, 0.7), expand = FALSE) +
  theme_void() +
  theme(
    plot.margin = margin(0, 0, 0, 0)
  )

(freq_title + depth_title) /
(overall_freq_hls+overall_depth_hls)/
  (overall_freq_sent+overall_depth_sent)/
  (overall_freq_pal+overall_depth_pal)/
  (overall_freq_allSat+overall_depth_allSat)/
  (overall_freq_station+overall_depth_station)

freq_col <-
  wrap_elements((overall_freq_hls / overall_freq_sent / overall_freq_pal / overall_freq_allSat/overall_freq_station) +
  plot_annotation(title = "Percent of time flooded",
                  theme = theme(
                    plot.title = element_text(
                      size = 19,
                      face = "bold",
                      hjust = 0.5
                      ))
                  ))

depth_col <-
  wrap_elements((overall_depth_hls / overall_depth_sent / overall_depth_pal / overall_depth_allSat/overall_depth_station) +
  plot_annotation(title = "Maximum flood depth (cm)",
                  theme = theme(
                    plot.title = element_text(
                      size = 19,
                      face = "bold",
                      hjust = 0.5
                    ))
  ))

freq_col | depth_col
ggsave(paste0(Dir,"Figures/overall_monthly_pattern_accuracy.png"),
       width=14,height=19,dpi=400,units = "in")
  
  
## 3. Plot residuals for each data source by temporal resolution and flood measure accuracy -------------------

temp_res_accuracy<-monthly_flood_dat_with_est2%>%
  mutate(
  # subtract mean from logger estimates to get error
  error_frequency_hls=mean_frequency_hls-flood_freq_tide,
  error_frequency_sent=mean_frequency_sent-flood_freq_tide,
  error_frequency_pal=mean_frequency_pal-flood_freq_tide,
  error_frequency_allSat=mean_frequency_allSat-flood_freq_tide,
  error_frequency_station=mean_frequency_station-flood_freq_tide,
  error_max_depth_hls=mean_max_depth_hls-max_depth_tide,
  error_max_depth_sent=mean_max_depth_sent-max_depth_tide,
  error_max_depth_pal=mean_max_depth_pal-max_depth_tide,
  error_max_depth_allSat=mean_max_depth_allSat-max_depth_tide,
  error_max_depth_station=mean_max_depth_station-max_depth_tide
  )%>%
  dplyr::select(-contains(c("upper","lower","mean")))%>%
  pivot_longer(
    cols = c(contains(c("error_","uncertainty_","n_images_"))),
    names_to = c(".value", "flood_pattern","data_source"),
    names_pattern = "(error|uncertainty|n_images)_(frequency|max_depth)_(.*)"
  )





freq_nimg<-ggerrorplot(temp_res_accuracy%>%
                filter(data_source!="station"&flood_pattern=="frequency"&!is.na(error))%>%
                mutate(error=abs(error))
              , x = "n_images", y = "error", 
              desc_stat = "mean_sd", 
              add = "jitter", 
              error.plot="pointrange",
              add.params = list(alpha=0.1)
  )+
  stat_summary(
    fun = mean,
    geom = "point",
    color = "red",
    size = 3
  ) +
    labs(x="Number of images per month",y="Prediction error (% time flooded)")+
    theme_bw(base_size = 14)+
    theme(
      axis.title.x = element_text(size = 18),
      axis.title.y = element_text(size = 18),
      axis.text.x  = element_text(size = 14),
      axis.text.y  = element_text(size = 14)
    )
  
freq_uncert<-ggerrorplot(temp_res_accuracy%>%
                filter(data_source!="station"&flood_pattern=="frequency"&!is.na(error))%>%
                mutate(error=abs(error),
                       uncertainty_bin=case_when(
                         uncertainty<=5~5,
                         uncertainty<=10&uncertainty>5~10,
                         uncertainty<=15&uncertainty>10~15,
                         uncertainty<=20&uncertainty>15~20,
                         uncertainty<=25&uncertainty>20~25,
                         uncertainty<=30&uncertainty>25~30,
                         uncertainty<=35&uncertainty>30~35,
                         uncertainty<=40&uncertainty>35~40,
                         uncertainty<=45&uncertainty>40~45,
                         uncertainty<=50&uncertainty>45~50,
                         uncertainty<=55&uncertainty>50~55,
                         uncertainty<=60&uncertainty>55~60,
                         uncertainty<=65&uncertainty>60~65,
                         uncertainty<=70&uncertainty>65~70,
                         uncertainty<=75&uncertainty>70~75,
                         uncertainty<=80&uncertainty>75~80,
                         uncertainty<=85&uncertainty>80~85
                       ))
              , x = "uncertainty_bin", y = "error", 
              desc_stat = "mean_sd",
              add = "jitter", 
              error.plot="pointrange",
              add.params = list(alpha=0.1)
  )+
  stat_summary(
    fun = mean,
    geom = "point",
    color = "red",
    size = 3
  )+
    labs(x="Flood indicator uncertainty (Width of 95% CI range)",y="Prediction error (% time flooded)")+
  theme_bw(base_size = 14)+
    theme(
      axis.title.x = element_text(size = 18),
      axis.title.y = element_text(size = 18),
      axis.text.x  = element_text(size = 14),
      axis.text.y  = element_text(size = 14)
    )

(freq_nimg/freq_uncert)+plot_layout(guides="collect",axis_titles = "collect")
ggsave(paste0(Dir,"Figures/Freq_accuracy_by_nimage_uncertainty.png"),
       width=8,height=12,dpi=400,units = "in")




depth_nimg<-ggerrorplot(temp_res_accuracy%>%
                         filter(data_source!="station"&flood_pattern=="max_depth"&!is.na(error))%>%
                         mutate(error=abs(error))
                       , x = "n_images", y = "error", 
                       desc_stat = "mean_sd", 
                       add = "jitter", 
                       error.plot="pointrange",
                       add.params = list(alpha=0.1)
)+
  stat_summary(
    fun = mean,
    geom = "point",
    color = "red",
    size = 3
  ) +
  labs(x="Number of images per month",y="Prediction error (Max flood depth cm)")+
  theme_bw(base_size = 14)+
  theme(
    axis.title.x = element_text(size = 18),
    axis.title.y = element_text(size = 18),
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )

depth_uncert<-ggerrorplot(temp_res_accuracy%>%
                           filter(data_source!="station"&flood_pattern=="max_depth"&!is.na(error))%>%
                           mutate(error=abs(error),
                                  uncertainty_bin=case_when(
                                    uncertainty<=5~5,
                                    uncertainty<=10&uncertainty>5~10,
                                    uncertainty<=15&uncertainty>10~15,
                                    uncertainty<=20&uncertainty>15~20,
                                    uncertainty<=25&uncertainty>20~25,
                                    uncertainty<=30&uncertainty>25~30,
                                    uncertainty<=35&uncertainty>30~35,
                                    uncertainty<=40&uncertainty>35~40,
                                    uncertainty<=45&uncertainty>40~45,
                                    uncertainty<=50&uncertainty>45~50,
                                    uncertainty<=55&uncertainty>50~55,
                                    uncertainty<=60&uncertainty>55~60,
                                    uncertainty<=65&uncertainty>60~65,
                                    uncertainty<=70&uncertainty>65~70,
                                    uncertainty<=75&uncertainty>70~75,
                                    uncertainty<=80&uncertainty>75~80,
                                    uncertainty<=85&uncertainty>80~85
                                  ))
                         , x = "uncertainty_bin", y = "error", 
                         desc_stat = "mean_sd",
                         add = "jitter", 
                         error.plot="pointrange",
                         add.params = list(alpha=0.1)
)+
  stat_summary(
    fun = mean,
    geom = "point",
    color = "red",
    size = 3
  )+
  labs(x="Flood indicator uncertainty (Width of 95% CI range)",y="Prediction error (Max flood depth cm)")+
  theme_bw(base_size = 14)+
  theme(
    axis.title.x = element_text(size = 18),
    axis.title.y = element_text(size = 18),
    axis.text.x  = element_text(size = 14),
    axis.text.y  = element_text(size = 14)
  )

(depth_nimg/depth_uncert)+plot_layout(guides="collect",axis_titles = "collect")
ggsave(paste0(Dir,"Figures/Maxdepth_accuracy_by_nimage_uncertainty.png"),
       width=8,height=12,dpi=400,units = "in")


(wrap_elements((freq_nimg/freq_uncert)+plot_layout(guides="collect",axis_titles = "collect"))+wrap_elements((depth_nimg/depth_uncert)+plot_layout(guides="collect",axis_titles = "collect")))+
  plot_annotation(tag_levels = "A")&
  theme(plot.tag=element_text(size=18,face="bold"))
  
ggsave(paste0(Dir,"Figures/Freq_depth_accuracy_by_nimage_uncertainty.png"),
       width=16,height=12,dpi=400,units = "in")

#---------------------------- old plots showing n images and uncertainty together
  
  hist(abs(temp_res_accuracy[temp_res_accuracy$flood_pattern=="frequency",]$error))
  lims <- quantile(abs(temp_res_accuracy[temp_res_accuracy$data_source!="station"&temp_res_accuracy$flood_pattern=="frequency",]$error), c(0.02, 0.98), na.rm = TRUE)
  
  ggplot(temp_res_accuracy%>%
           filter(data_source!="station"&flood_pattern=="frequency")%>%
           mutate(error=abs(error),
                  error=case_when(
                    error>lims[2]~lims[2],
                    error<lims[1]~lims[1],
                    TRUE~error
                  ))
         ,aes(
           x=n_images,y=uncertainty
         ))+
    geom_point(aes(color=error,size=error))+
    scale_size_continuous()+ 
    scale_color_viridis_c()+
    scale_y_continuous(breaks=c(10,20,30,40,50,60,70,80))+
    scale_x_continuous(breaks=c(1,2,3,4,5,6,7,8,9,10))+
    guides(
      size = "none"
    )+
    labs(x="Number of images per month",y="Uncertainty of depth predictions (95% CI range size)",color="% time flooded\nabsolute error")+
    theme_classic(base_size=18)




hist(abs(temp_res_accuracy[temp_res_accuracy$flood_pattern=="max_depth",]$error))
lims <- quantile(abs(temp_res_accuracy[temp_res_accuracy$data_source!="station"&temp_res_accuracy$flood_pattern=="max_depth",]$error), c(0.02, 0.98), na.rm = TRUE)

ggplot(temp_res_accuracy%>%
         filter(data_source!="station"&flood_pattern=="max_depth")%>%
         mutate(error=abs(error),
                error=case_when(
                  error>lims[2]~lims[2],
                  error<lims[1]~lims[1],
                  TRUE~error
                ))
       ,aes(
  x=n_images,y=uncertainty
))+
  geom_point(aes(color=error,size=error))+
  scale_size_continuous()+ 
  scale_color_viridis_c()+
     guides(
         size = "none"
       )+
  labs(x="Number of images per month",y="Uncertainty of depth predictions (95% CI range size)",color="Max flood depth\nabsolute error")+
  theme_classic(base_size=18)


