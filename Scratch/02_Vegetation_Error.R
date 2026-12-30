library(tidyverse)
library(sf)
library(terra)
library(DirichletReg)# model family when dependent var is multiple component proportions https://kamran-afzali.github.io/posts/2025-02-25/Dir_Reg.html




## Account for vegetation misclassification error
# Don’t have systematic way of collecting validation data at the resolution of the veg map- don’t call it an accuracy assessment. 
# Get an estimate of how accurately the map is depicting vegetation at our samples to better estimate the relationship between vegetation and nests.

# estimate true (ground truthed) veg proportion as ~ classified proportion + time + region (since error was shown to vary by region); then use the estimated veg proportion in the model
# build a model that estimates all cover types- want to also evaluate the veg layer as a whole.


#don't have complete information in the dom sp cover. Need to use cover class categories.
#multi variate ordinal regression will model all vegetation classes together (more of one class will limit the amounts of the other classes at a site)
# need to calculate percent cover from map and then assign to the cover class bins.

#use sharp SALS density map to reference regions

Dir<-"R:/Emily F/Dissertation/01_ch_nest_modeling/Data/"

#list raster files
file_list<-unlist(map(paste0(Dir,"Inputs/Correll_Marsh_Zones"),~list.files(.,pattern = "DEM.tif$",full.names=T)))

#read as raster layers
veg_map<-map(file_list,rast)

#class codes:
#high=1
#low=2
#mud=4
#phrag=5
#pool/panne=6
#stream=7
#terr border=8
#upland=9

#high
#low
#invasives=phrag
#pannes/channels/creeks/pools=pool/panne
#water = rivers, large ponds, open water
#terr border=saltmarsh border, brackish border?
#upland
#Cover classes:
#0 – 0% cover

#0.5 – <1% cover

#1 – 1-5% cover 

#2 – 6-10% cover

#3 – 11-25% cover

#4 – 26-50% cover

#5 – 51-75% cover

#6 – 76-100% cover



# rapid vegetation data (measured within a 50m radius circle)
rapid_dat<-read.csv(paste0(Dir,"Inputs/Survey Database/Rapid_Vegetation_20230303_updated.csv"),na.strings=c("",".","NULL","NA"))%>%
  rename(id=BirdPtID)%>%
  mutate(Date=mdy(Date),
         year=as.factor(year(Date)),
         ObserverInitials=ifelse(is.na(ObserverInitials),as.factor(CooperatorCode),as.factor(ObserverInitials)))%>%
  #2023 had not been QA/QC-ed yet 
  filter(year!=2023)


## 3. Add location data for the veg points
#--------------------------------------------------------------------
rapid_dat<-read.csv(paste0(Dir,"Inputs/Survey Database/All_points_attribute_table_20230426.csv"))%>%
  rename(id=region_ID)%>%
  dplyr::select("id","Long"="POINT_X","Lat"="POINT_Y","PatchID","local_ID")%>%
  mutate(PatchID=ifelse(PatchID=="-9999",sub("[[:digit:]].*","",local_ID),PatchID))%>%
  dplyr::select(-local_ID)%>%
  right_join(rapid_dat,by="id")%>%
  filter(!(is.na(Lat)&is.na(Long)))


rapid_dat2<-rapid_dat%>%
  ## remove rows that have no data (all NAs) or that are missing tide and observer information
  filter(!(if_all(contains(c("Dom","Sp")), ~is.na(.x))))%>%
  #filter(!is.na(ObserverInitials)|!is.na(SHARPTide))%>%
  ## Select important variables (Dont include categorical cover classes here, need to model them to account for error):
  dplyr::select(id, PatchID,Lat, Long, year,Date,SHARPTide,Time,ObserverInitials,CooperatorCode,contains("CC"))%>%
  ## condense tide into high vs low tide, use to account for observer ability to see the entire marsh.
  mutate(SHARPTide=case_when(
    SHARPTide%in%c("High","High/Rising","High/Falling")~"High",
    SHARPTide%in%c("Low","Low/Rising","Low/Falling")~"Low"),
    SHARPTide=as.factor(SHARPTide))%>%
  ## remove duplicate records  
  distinct(pick(c("id","year","Date","Time")),.keep_all = TRUE)%>%
  #ungroup()
  ## pick the latest survey within a given year
  # order in descending dates. Duplicate only removes the records after the first occurrence.
  group_by(id,year)%>%
  arrange(desc(Date))
rapid_dat2$latest <- as.numeric(!duplicated(rapid_dat2$id))
rapid_dat2<-  ungroup(rapid_dat2)
rapid_dat2<-mutate(rapid_dat2,doy=yday(ymd(Date)))

#Select only the last surveys in each year and remove surveys later than aug and before may
# how many duplicate annual surveys are there? (182) some of these are duplicate entries.
t<-rapid_dat2%>% 
  group_by(id, year) %>% 
  mutate(num_dups = n(), 
         dup_id = row_number()) %>% 
  ungroup() %>% 
  mutate(is_duplicated = dup_id > 1)
t%>%
  filter(num_dups>1)%>%
  group_by(id,year)%>%
  count()%>%
  nrow()
rapid_dat2<-t%>%
  filter(is_duplicated==FALSE&(doy>120&doy<245))


#read reference data- 50 m radius plots with vegetation proportions
ref<-read.csv(paste0(Dir,"Outputs/Survey_Vegetation/processed_rapid_veg.csv"))%>%
  mutate(Date=ymd(Date))%>%
  # select only the cover class variables
  dplyr::select(id,year,Lat,Long,high_marsh_pct,low_marsh_pct)%>%
  st_as_sf(coords=c("Long","Lat"),crs="EPSG:4269")%>%
  st_transform("EPSG:26918")
# add regions
ref<-mutate(ref,region=NA)
# convert to SpatVector
ref_vect <- vect(ref)
region_list<-c(1:8)
ref_temp<-list()
for(i in 2:length(veg_map)){
# create a constant raster with value 1 (or any constant) (says change any values between -inf and inf to 1)
const_r <- classify(veg_map[[i]], cbind(-Inf, Inf, region_list[i]))

# extract constant value for each point
vals <- extract(const_r, ref_vect)
# add to sf
ref$region <- vals[,2]   # column 2 is the extracted value
ref_temp[[i]]<-filter(ref,!is.na(region)) #filter out just the rows within the region
}

ref2<-do.call('rbind',ref_temp)
dupes <- ref2[duplicated(ref2[c("id", "year")]) | 
              duplicated(ref2[c("id", "year")], fromLast = TRUE), ]

# get mapped proportions at each plot by summarizing map within 50m buffers
# convert SHARP veg survey points to buffers
ref_buff<-st_buffer(ref2,50)

#list for the 8 region outputs
out_list<-list()

#constants for area calculations
area_pix<-round(res(vg_cls[[1]])[1]^2)
area_buff<-as.numeric(st_area(nests_buffs[[k]])[1])#30m diameter circle (15m buff)


#*exact_extract returns cells from the raster that are covered by the polygons. It won't return values for polygons that don't overlap the RS data.
#for each regional zone (1-8) along the east coast...
for(i in 1:length(vg_cls)) {
  #summarize the number of cells weighted by proportion of coverage within each nest buffer (coverage fraction)
  out_list[[i]]<-exact_extract(vg_cls[[i]], st_transform(nests_buffs[[k]],crs(vg_cls[[1]])), #set coord system of nest points to raster layer
                               function(df) summarize(group_by(df,value,id),n=sum(coverage_fraction),.groups='drop'),
                               summarize_df=T,include_cols='id')%>%
    #convert cell count to area by multiplying count by cell area. 
    #then calculate the proportional area of each veg class
    mutate(area=n*area_pix,
           prop_area=round(area/area_buff,digits=3),
           #this will generate accurate region assignments for locations (use these)
           region=zones[i])%>%
    ungroup()%>%
    #join additional attributes
    left_join(veg_class,by="value")%>%
    dplyr::select(-c("value","area","n"))%>%
    pivot_wider(names_from= "veg_class",values_from = "prop_area")%>%
    # if a location only has "NA" as a cover class, remove. Those locations are outside the marsh area for this region.
    filter(!if_all(contains(veg_class$veg_class),is.na))%>%
    # if the table has an NA column, remove
    dplyr::select(id,region,contains(veg_class$veg_class))%>% 
    #assign 0's to veg classes that are absent from nest buffers in marsh area
    replace(is.na(.), 0)
}

#empty region dataframes indicate no nests in that region

# Make sure locations in all regions have all veg classes sampled 
# Vector of columns you want in the data.frames (the names of each vegetation class)
nms <- veg_class$veg_class   
# if a DF is missing a veg class, it didn't appear at any locations in that region. Add the class and fill with zero % cover.
for(i in 1:length(out_list)){
  # Find names of missing columns by comparing dataframe columns to vector of desired column names  
  Missing <- setdiff(nms, names(out_list[[i]]))  
  # Add missing columns, fill observations with '0's (0% cover)
  out_list[[i]][Missing] <- 0                    
  
}

#combine vegetation values for nests across all regions into 1 dataframe
veg_prop<-do.call("rbind",out_list)%>%
  # some points overlap marsh area in two regions (rasters overlap). Just pick the values from one region.
  distinct(id,.keep_all=T)



# prepare data for dirichlet regression
ref_dat<- ref_buff
