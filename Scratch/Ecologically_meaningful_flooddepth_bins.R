# 3. Categorize surface depths into 3 prediction classes ----------------------
# the final logger datasets for analysis are logger_noaa_join2 and station_dat3
# should have the logger and site, surf_depth, tide_label, type, monitoring period, datetime=datetime_logger or datetime
# in this last step we'll add a categorical variable classfying different flood depths

# check what the different temporal res are for the logger data
unique(logger_noaa_join2$step)

# check the amount of time it takes on average across the loggers for water levels to change about 6 cm
level_change<-logger_noaa_join2%>%
  arrange(logger, datetime_logger) %>%
  group_by(logger, monitoring_period) %>%
  mutate(change=case_when(
    step==5~surf_depth-lag(surf_depth,12),
    step==6~surf_depth-lag(surf_depth,10),
    step==10~surf_depth-lag(surf_depth,6),
    step==15~surf_depth-lag(surf_depth,4),
    step==30~surf_depth-lag(surf_depth,2),
  ))%>%
  summarise(mean_change=round(100*mean(abs(change),na.rm=T)))%>%
  ungroup()
hist(level_change$mean_change)
summarise(level_change,mean_change=mean(mean_change,na.rm=T))
count(group_by(level_change,mean_change))
# varies a lot depending on how close loggers are to tidal inlets/streams, but 1 hr results in a mean change of 7 cm


# format the logger data
final_logger_dat <- logger_noaa_join2 %>%
  # select the relevant variables
  select(logger, site, surf_depth, tide_label, type, monitoring_period, NADVpMLLW,elevation_navd88,lat,long,state,
         datetime = datetime_logger, step) %>%
  # make sure depths are no more precise than 1cm
  mutate(surf_depth=round(surf_depth,2))%>%
  # create a variable that marks what water levels to use for ground water loggers
  # these loggers do not capture specific depths above the ground
  # but we can use the periods immediately after the water rises to the surface and before it lowers as indicators of when there was minor flooding
  arrange(logger, datetime) %>%
  group_by(logger, monitoring_period) %>%
  group_modify(~ {
    df <- .x
    # a) mark transition points when water levels move below and above ground 
    df$threshold <- ifelse(
      #either when level is 0 or moves between + and - water levels
      df$surf_depth == 0 |
        sign(df$surf_depth) != sign(dplyr::lag(df$surf_depth)),
      1, 0
    )
    # mask out any records without a lag
    df$threshold[is.na(df$threshold)] <- 0 
    
    # b) indicate the direction that water levels are moving at transition points
    # if the prior time step was positive, water level is falling, if negative, it's rising
    df$water_dir <- dplyr::case_when(
      df$threshold == 1 & dplyr::lag(df$surf_depth, 2) > 0 ~ "falling",
      df$threshold == 1 & dplyr::lag(df$surf_depth, 2) < 0 ~ "rising",
      TRUE ~ NA_character_
    )
    # c) buffer transition points to the prior 30 min if falling, leading 30 min if rising
    # 60 min tends to capture about 7 cm of water level change after checking the NOAA water level data
    # window size per row
    win <- dplyr::case_when(
      df$step == 5  ~ 12,
      df$step == 6  ~ 10,
      df$step == 10 ~ 6,
      df$step == 15 ~ 4,
      df$step == 30 ~ 2,
      TRUE ~ 0
    )
    
    n <- nrow(df)
    
    # d) buffer transition points forward for falling water
    df$water_dir_forward <- map_chr(seq_len(n), function(i) { #for each row, check x rows ahead for falling transition flag
      rng <- i:min(n, i + win[i])
      if (any(df$water_dir[rng] == "falling", na.rm = TRUE)) "falling" else NA_character_ # buffer these rows behind the flag
    })
    
    # e) buffer transition points backward for rising water
    df$water_dir_backward <- map_chr(seq_len(n), function(i) { #for each row, check x rows behind for rising transition flag
      rng <- max(1, i - win[i]):i
      if (any(df$water_dir[rng] == "rising", na.rm = TRUE)) "rising" else NA_character_ #buffer these rows ahead of the flag
    })
    
    # f) combine direction flags
    df$water_dir2 <- coalesce(df$water_dir, df$water_dir_forward, df$water_dir_backward)
    
    df})%>%
  # add a variable indicating if its NOAA data being interpolated at the logger location
  mutate(noaa=0,
         # group into depth classes, use separate rules for ground vs non ground water loggers
         depth_class=case_when(
           type!="ground" & surf_depth>=0 & surf_depth<=0.06 ~ "0-6cm",
           type!="ground" & surf_depth>0.06 & surf_depth<=0.22 ~ "7-22cm",
           type!="ground" & surf_depth>0.22 ~ ">22cm",
           type!="ground" & surf_depth<0 ~ "no flooding",
           # for ground wells, only highlight the 0-2cm category for periods when water levels are close to the ground surface
           type=="ground" & !is.na(water_dir2) ~ "0-6cm",
           type=="ground" & is.na(water_dir2) & surf_depth <0 ~ "no flooding",
           type=="ground" & is.na(water_dir2) & surf_depth >0 ~ "unknown depth"
         ))%>%
  ungroup()%>%
  dplyr::select(-water_dir_backward,-water_dir_forward,-threshold,-step,-water_dir,-water_dir2)




# format the extrapolated NOAA data
final_noaa_dat <- station_dat3 %>%
  # select the relevant variables
  select(logger=loggers, site, surf_depth, tide_label, monitoring_period,NADVpMLLW,elevation_navd88,lat,long,state,
         datetime) %>%
  # add logger type
  left_join(final_logger_dat%>%distinct(logger,type),by="logger")%>%
  # create a variable that marks what water levels to use for ground water loggers
  # these loggers do not capture specific depths above the ground
  # but we can use the periods immediately after the water rises to the surface and before it lowers as indicators of when there was minor flooding
  arrange(logger, datetime) %>%
  group_by(logger, monitoring_period) %>%
  group_modify(~ {
    df <- .x
    # a) mark transition points when water levels move below and above ground 
    df$threshold <- ifelse(
      #either when level is 0 or moves between + and - water levels
      df$surf_depth == 0 |
        sign(df$surf_depth) != sign(dplyr::lag(df$surf_depth)),
      1, 0
    )
    # mask out any records without a lag
    df$threshold[is.na(df$threshold)] <- 0 
    
    # b) indicate the direction that water levels are moving at transition points
    # if the prior time step was positive, water level is falling, if negative, it's rising
    df$water_dir <- dplyr::case_when(
      df$threshold == 1 & dplyr::lag(df$surf_depth, 2) > 0 ~ "falling",
      df$threshold == 1 & dplyr::lag(df$surf_depth, 2) < 0 ~ "rising",
      TRUE ~ NA_character_
    )
    # c) buffer transition points to the prior 30 min if falling, leading 30 min if rising
    # 30 min tends to capture about 4 cm of water level change after checking the NOAA water level data
    # window size per row is 5 since all noaa data is in intervals of 6min
    
    n <- nrow(df)
    
    # d) buffer transition points forward for falling water
    df$water_dir_forward <- map_chr(seq_len(n), function(i) { #for each row, check x rows ahead for falling transition flag
      rng <- i:min(n, i + 5)
      if (any(df$water_dir[rng] == "falling", na.rm = TRUE)) "falling" else NA_character_ # buffer these rows behind the flag
    })
    
    # e) buffer transition points backward for rising water
    df$water_dir_backward <- map_chr(seq_len(n), function(i) { #for each row, check x rows behind for rising transition flag
      rng <- max(1, i - 5):i
      if (any(df$water_dir[rng] == "rising", na.rm = TRUE)) "rising" else NA_character_ #buffer these rows ahead of the flag
    })
    
    # f) combine direction flags
    df$water_dir2 <- coalesce(df$water_dir, df$water_dir_forward, df$water_dir_backward)
    
    df})%>%
  # add a variable indicating if its NOAA data being interpolated at the logger location
  mutate(noaa=1,
         # group into depth classes, use separate rules for ground vs non ground water loggers
         depth_class=case_when(
           type!="ground" & surf_depth>=0 & surf_depth<=0.06 ~ "0-6cm",
           type!="ground" & surf_depth>0.06 & surf_depth<=0.22 ~ "7-22cm",
           type!="ground" & surf_depth>0.22 ~ ">22cm",
           type!="ground" & surf_depth<0 ~ "no flooding",
           # for ground wells, only highlight the 0-2cm category for periods when water levels are close to the ground surface
           type=="ground" & !is.na(water_dir2) ~ "0-6cm",
           type=="ground" & is.na(water_dir2) & surf_depth <0 ~ "no flooding",
           type=="ground" & is.na(water_dir2) & surf_depth >0 ~ "unknown depth"
         ))%>%
  ungroup()%>%
  dplyr::select(-water_dir_backward,-water_dir_forward,-threshold,-water_dir,-water_dir2)
