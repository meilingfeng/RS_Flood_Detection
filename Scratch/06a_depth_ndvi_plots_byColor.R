max_mean <- max(pcc_depth_all_sum$mean_PCC, na.rm = TRUE)
max_n    <- max(pcc_depth_all_sum$n, na.rm = TRUE)

ggplot(pcc_depth_all_sum,aes(x=depth_5cm))+
  geom_col(aes(y = n /max_n * max_mean), 
           fill = "grey85", alpha = 0.6) +
  geom_point(aes(y=mean_PCC, color=NDVI_25),size=1.5)+
  geom_errorbar(
    aes(ymin=mean_PCC-CI_PCC, ymax=mean_PCC+CI_PCC, color=NDVI_25),
    width=0.15#,color="red"
  )+
  scale_color_continuous(palette =  c("olivedrab1", "olivedrab3", "olivedrab4"), name = "NDVI",
                         limits=c(-1,1)) +
  scale_y_continuous(
    name = "Mean percent of floods correctly classified ± 95% CI",
    limits = c(0,1),
    sec.axis = sec_axis(
      trans = ~ . * max_n / max_mean,
      name = "Total observations"
    )
  )+
  scale_x_continuous(
    limits=c(-10,100),
    breaks = seq(0,100,by=10),
    name = "Flood depth (cm)"
  )+
  # annotate("rect",
  #         xmin = 0, xmax = 6,   # highlight categories 1 through 3
  #         ymin = -Inf, ymax = Inf,
  #         fill = "lightblue", alpha = 0.3)+
  # annotate("rect",
  #         xmin = 7, xmax = 22,   # highlight categories 1 through 3
  #         ymin = -Inf, ymax = Inf,
  #         fill = "mediumblue", alpha = 0.3)+
  theme_classic(base_size = 12)