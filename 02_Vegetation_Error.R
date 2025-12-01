library(tidyverse)
library(sf)
library(terra)

## Account for vegetation misclassification error
# Two potential ways:
# 1) estimate true (ground truthed) veg proportion as ~ classified proportion + time + region (since error was shown to vary by region); then use the estimated veg proportion in the model
# 2) 

# Response design
# spatial assessment unit- vegetation plot? or image pixel?
#classes - veg types
# source of refrence data - vegetation surveys, field visits and dates
# information collected from reference data- proportions later converted to class label?
# rules for assigning class labels from reference data or vice versa
  # be explicit that labels were determined by humans unaware of map classes and that error could arise from label error and time gaps.
# how is agreement between map and reference classes defined? equal proportions


Dir<-"D:/Dissertation/01_ch_nest_modeling/Data/"

#list raster files
file_list<-unlist(map(paste0(Dir,"Inputs/Correll_Marsh_Zones"),~list.files(.,pattern = "DEM.tif$",full.names=T)))

#read as raster layers
veg_map<-map(file_list,rast)

#read reference data- 50 m radius plots with vegetation proportions
ref<- read.csv(paste0(Dir,"Inputs/Survey Database/Rapid_Vegetation_20230303_updated.csv"),na.strings=c("",".","NULL","NA"))%>%
  rename(id=BirdPtID)%>%
  mutate(Date=mdy(Date),
         year=as.factor(year(Date)),
         ObserverInitials=ifelse(is.na(ObserverInitials),as.factor(CooperatorCode),as.factor(ObserverInitials)))%>%
  #2023 had not been QA/QC-ed yet 
  filter(year!=2023)
ref2<-read.csv(paste0(Dir,"Outputs/Survey_Vegetation/processed_rapid_veg.csv"))%>%
  mutate(Date=ymd(Date))
  #use the cover classes in the original data file but filter to the cleaned records with coordinates
ref3<- left_join(ref2,ref%>%dplyr::select(id, Date,Time,contains(c("OpenWater","Wrack","CC"))),by=c("id","Date","Time"))
  # Remove duplicated rows
ref4 <- ref3[!duplicated(ref3), ]
  # select only the cover class variables
ref4<- ref4%>%
  dplyr::select(-SHARPTide,-PatchID,-Time,-ObserverInitials,-DeadSnags,-contains("pct"))

#Spatial units, agreement definitions and labels
#accuracy assessment at the 50m plots
# either label as cover classes or select plots that have a 6 for only one class (pure areas)
#Cover classes:
#0 – 0% cover
#0.5 – <1% cover
#1 – 1-5% cover 
#2 – 6-10% cover
#3 – 11-25% cover
#4 – 26-5% cover
#5 – 51-75% cover
#6 – 76-100% cover
ref_dom<-ref4 %>%
  rowwise() %>%
  filter(
    any(c_across(contains(c("CC","Water"))) == 6),
    sum(c_across(contains(c("CC","Water")))) <= 8
  ) %>%
  ungroup()


##??? if I'm assessing by proportion, how many samples do I collect? Is this only for the pure pixel analysis?
# do the proportiona analysis for the regression method- calculate map proportions for all plots in ref 4
## sample size function (Cochran 1977) - balances equal and proportional area allocation
sampleSize<-function(uniq_n, wi, ui, so, r){
  #get SD of users accuracy
  si <- sqrt(ui*(1-ui))
  
  #calc the total samples needed
  sample_n <- round((sum(wi*si)/so)^2)
  
  #identify rare classes and assign them rare class sample size
  class_sample_n <- wi
  class_sample_n[class_sample_n<0.1]<-r
  
  #allocate remaining samples among non-rare classes
    #subtract rare samples
  remaining_sample= sample_n-(r*length(wi[wi<0.1]))
    # divide remaining samples among classes based on their weight
      #get relative weights among remaining classes
    large_wi<- uniq_n[wi>0.1]/sum(uniq_n[wi>0.1])
      #multiply proportion by remaining samples
    class_sample_n[wi>0.1]<-large_wi*remaining_sample
    #round each class sample size to nearest integer
    class_sample_n<- round(class_sample_n)
    
    return(class_sample_n)
    return(sample_n)
}

#for each zone
#for(i in 1:length(veg_map)){
img<-veg_map[[3]]

#calculate sample size function inputs:
# 1. class weights- proportion area in the classified map
#count the number of pixels in each veg class
classes<-c(1,2,4,5,6,7,8,9)
count_specific<-c()
count_specific <- map(classes,function(x){global(img == x, fun = "sum", na.rm = TRUE)})
count_specific2<-unlist(count_specific)
#get the area weight of each veg class
wi <- sapply(count_specific2, function(x){x/sum(count_specific2)})

# 2. desired users accuracy (commission error, false negatives)
  # test different numbers
ui <- rep(0.9, length(wi))

# 3. the standard error for overall accuracy  (test numbers here too)

so <- 0.01

#4. sample size to assign to rare classes (20-100)

r <- 20

sampleSize(count_specific2,wi,ui,so,r)

#}

