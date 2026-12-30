hls_ind<-hls2%>%
  mutate(pheno=(GREEN-RED)/(GREEN+RED),
         evi= 2.5*(NIR - RED)/(NIR + 6 * RED - 7.5 * BLUE + 1), #Huete, 1998
         NDWIflats=(RED-SWIR1)/(RED+SWIR1),
         FLATS_og= 1-(1/(exp(-1.57+19.97+NDWIflats-68.55*pheno))), #original FLATS equation from Narron et al
         FLATS=expit(-1.57+(19.97*NDWIflats)+(68.55*pheno)), #original FLATS coefs using an expit backtransform
         FLATS_og_fix= 1-(1/(1+exp(-1.57+19.97+NDWIflats-68.55*pheno))),#original FLATS coefs using a manual backtransform
         FLATS_plus=1-(1/(1+exp(1.51+12.5+NDWIflats-41.2*evi))), # FLATS+ is from Julien et al who expanded FLATS beyond Landsat to other sensors and fixed a typo in the og FLATs
         NDWIxu=(GREEN-SWIR1)/(GREEN+SWIR1),
         NDWImcf=(GREEN-NIR)/(GREEN+NIR),
         NDVI= -1*((NIR-RED)/(NIR+RED)),#make it inverse
         TCWet=(0.1511*BLUE)+(0.1973*GREEN)+(0.3283*RED)+(0.3407*NIR)-(0.7117*SWIR1)-(0.4559*SWIR2),
         WIfisher=1.7204+(171*GREEN)+(3*RED)-(70*NIR)-(45*SWIR1)-(71*SWIR2))%>%
  dplyr::select(-c("pheno","NDWIflats"))%>%
  #remove pixels from the same day (usually just a few minutes apart) - take the max- Assume different days are different flood cycles.
  group_by(logger,site,satellite_date)%>%
  filter(NDVI==max(NDVI))%>% #use NDVI because it is one of the most correlated WIs with logger depth
  ungroup()