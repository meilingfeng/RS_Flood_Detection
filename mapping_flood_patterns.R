library(sf)
library(terra)
library(mapview)
library(tidyverse)

Dir<-"R:/Emily F/Dissertation/02_ch_flood_risk_detection/Data"

ndvi<-map(list.files(path=paste0(Dir,"/Inputs/Environmental_Covariates/HLS_timeseries/HLS_GEEextract/NDVI_in_zones/"), pattern = ".tif$",full.names = T),rast)

brt<-load(paste0(Dir,"/Outputs/final_monthly_flood_mod.RDS"))

# predict to spatial surface
#--------------------------------------------------------------------------------
#empty list to hold prediction surfaces
brt_predict_2016<-list()
brt_predict_2017<-list()
brt_predict_2018<-list()
brt_predict_2019<-list()
brt_predict_2020<-list()
brt_predict_2021<-list()
brt_predict_2022<-list()
brt_predict_2023<-list()
brt_predict_2024<-list()
brt_predict_2025<-list()



#load 30m aligned predictor variables (from script 02b)
#veg_class<-map(unlist(map(paste0(path_out,"2026_outputs/environmental_predictors_30m_aligned/Veg_classes"),~list.files(.,pattern = ".tif$",full.names=T))),rast)
veg_class<-map(unlist(map(paste0(path_out,"Pre_2026_outputs/environmental_predictors_30m_aligned/Correll_Marsh_Zones"),~list.files(.,pattern = "30align.tif$",full.names=T))),rast)
himarsh<-map(unlist(map(paste0(path_out,"2026_outputs/environmental_predictors_30m_aligned/Veg_classes/HIMARSH"),~list.files(.,pattern = ".tif$",full.names=T))),rast)
uvvr_mean<-map(unlist(map(paste0(path_out,"2026_outputs/environmental_predictors_30m_aligned/UVVR/UVVR_mean"),~list.files(.,pattern = ".tif$",full.names=T))),rast)
uvvr_diff<-map(unlist(map(paste0(path_out,"2026_outputs/environmental_predictors_30m_aligned/UVVR/UVVR_diff"),~list.files(.,pattern = ".tif$",full.names=T))),rast)
tideres<-map(unlist(map(paste0(path_out,"2026_outputs/environmental_predictors_30m_aligned/Tidal_restriction"),~list.files(.,pattern = ".tif$",full.names=T))),rast)
pc1<-map(unlist(map(paste0(path_out,"2026_outputs/environmental_predictors_30m_aligned/NAIP/PCA"),~list.files(.,pattern = "^pc1",full.names=T))),rast)
pc2<-map(unlist(map(paste0(path_out,"2026_outputs/environmental_predictors_30m_aligned/NAIP/PCA"),~list.files(.,pattern = "^pc2",full.names=T))),rast)
pc3<-map(unlist(map(paste0(path_out,"2026_outputs/environmental_predictors_30m_aligned/NAIP/PCA"),~list.files(.,pattern = "^pc3",full.names=T))),rast)
NDVI<-map(unlist(map(paste0(path_out,"2026_outputs/environmental_predictors_30m_aligned/NAIP/NDVI"),~list.files(.,pattern = ".tif$",full.names=T))),rast)
elevation<-map(unlist(map(paste0(path_out,"2026_outputs/environmental_predictors_30m_aligned/Elevation/3DEP"),~list.files(.,pattern = ".tif$",full.names=T))),rast)

#Predict across each zone
#----------------------------------------------------------------------------------
for (i in 6:length(himarsh)){
  
  # a) load raster predictor layers for a particular zone 
  # Fixes that need to be applied to script 02b - (3,5,8, misaligned extents with elevation, 5 also is misaligned for UVVR)
  if(i %in% c(3,5,8)){
    elevation[[i]]<-extend(elevation[[i]],himarsh[[i]])
  }
  if(i == 5){
    uvvr_mean[[i]]<-extend(uvvr_mean[[i]],himarsh[[i]])
    uvvr_mean[[i]]<-crop(uvvr_mean[[i]],himarsh[[i]])
    uvvr_mean[[i]]<-resample(uvvr_mean[[i]],himarsh[[i]], method="mean")
    uvvr_diff[[i]]<-extend(uvvr_diff[[i]],himarsh[[i]])
    uvvr_diff[[i]]<-crop(uvvr_diff[[i]],himarsh[[i]])
  }
  predictors<-rast(list(himarsh[[i]],uvvr_mean[[i]],uvvr_diff[[i]],tideres[[i]],pc1[[i]],pc2[[i]],pc3[[i]],NDVI[[i]],elevation[[i]]))
  
  # b) name layers as their variables 
  names(predictors)<-c("HIMARSH","uvvr_mean","uvvr_diff","tideres","pc1","pc2","pc3","NDVI","elevation")
  
  # c) select just the layers that were used as predictor variables in the model
  mod_preds<-predictors[[names(predictors)%in%all_terms]]
  
  # d) Add latitude to predictor list
  lat<-rast(crs=crs(mod_preds[[1]]),extent=ext(mod_preds[[1]]),resolution=res(mod_preds[[1]]),vals=xyFromCell(terra::project(mod_preds[[1]],"EPSG:4617"),1:ncell(mod_preds[[1]]))[,2])
  
  mod_preds<-rast(list(mod_preds,lat))
  names(mod_preds[[nlyr(mod_preds)]])<-"Latitude"
  
  #rename variables
  names(mod_preds)<-c("Proportion high marsh", "Mean UVVR", "Change in UVVR","Tidal restriction", "R,B,G,NIR PC1", "R,B,G,NIR PC2", "R,B,G,NIR PC3","NDVI","Elevation","Latitude")
  
  
  # f) set areas outside marsh to NA (mask all predictors with marsh area)
  #class values in layers
  #HIMARSH = 1
  #LOMARSH=2
  #MUDFLAT=4
  #PHRAG=5
  #TERRBRD=8
  #STREAM=7
  #POOL/PANNE=6
  mask<-veg_class[[i]]
  mask[mask==0|mask==9|mask==7]<-NA
  preds_mask<-list()
  for(j in 1:nlyr(mod_preds)){
    preds_mask[[j]]<-mask(mod_preds[[j]],mask)
  }
  
  
  # turn back from list to raster stack
  preds_mask2<-rast(preds_mask)
  names(preds_mask2)<-names(mod_preds)
  
  
  # g) PREDICT
  brt_predict_pres[[i]]<- mask(predict(preds_mask2, brt_pres, 
                                       n.trees=brt_pres$gbm.call$best.trees, type="response"),
                               mask)
  brt_predict_surv[[i]]<- mask(predict(preds_mask2, brt_surv, 
                                       n.trees=brt_surv$gbm.call$best.trees, type="response"),
                               mask)
  
  brt_predict_diff[[i]]<-brt_predict_pres[[i]]-brt_predict_surv[[i]] #subtract success from pres, so neg means success was higher, pres lower
  
  # f) Write predicted values to rasters
  writeRaster(brt_predict_pres[[i]],paste0(path_out,"2026_outputs/Nest_Predictions/Nest_occurrence/",speciesnames[s],"/",speciesnames[s],"_z",i,"_occur_BRT_30m2.tif"),overwrite=T)
  writeRaster(brt_predict_surv[[i]],paste0(path_out,"2026_outputs/Nest_Predictions/Nest_success/",speciesnames[s],"/",speciesnames[s],"_z",i,"_success_BRT_30m2.tif"),overwrite=T)
  writeRaster(brt_predict_diff[[i]],paste0(path_out,"2026_outputs/Nest_Predictions/Difference_layers/",speciesnames[s],"/",speciesnames[s],"_z",i,"_diff_BRT_30m2.tif"),overwrite=T)
  
  
  #take the average difference in the region
  brt_predict_diff_avg[[i]]<-global(brt_predict_diff[[i]], fun = mean, na.rm = TRUE)
  
}
}
}
for(i in 1:length(himarsh)){
  
  temp<-rast(paste0(path_out,"2026_outputs/Nest_Predictions/Difference_layers/",speciesnames[s],"/",speciesnames[s],"_z",i,"_diff_BRT_30m2.tif"))
  
  brt_predict_diff_avg[[i]]<-global(temp, fun = mean, na.rm = TRUE)
}

brt_predict_diff_quant<-list()
temp<-list()
for(i in 1:length(himarsh)){
  
  temp[[i]]<-values(rast(paste0(path_out,"2026_outputs/Nest_Predictions/Difference_layers/",speciesnames[s],"/",speciesnames[s],"_z",i,"_diff_BRT_30m2.tif")), mat = FALSE)
  brt_predict_diff_quant[[i]]<- quantile(temp[[i]], probs = c(0.25, 0.75), na.rm = TRUE)
  
}
quantile(unlist(temp), probs=c(0.025,0.975),na.rm=T)
