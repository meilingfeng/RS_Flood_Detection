library(tidyverse)

# Script goals:
# get summary stats about the environmental characteristics of tidal marshes in the northeast
# nest heights of birds
# veg height
# veg compositions
# tidal ranges?

Dir<-"D:/Dissertation/01_ch_nest_modeling/"

dat<-read.csv(paste0(Dir,"Data/Demographic Database/Veg_2011-2024.csv"),na.strings=c("","NOT REC"))%>%
  filter(PointType=="Nest")%>%
  select(VegPointID,Site, Dist.Lip.To.Ground,contains(".Avg"))%>%
  mutate(across(ends_with(".Avg"), ~as.numeric(.x))) %>%
  rowwise() %>%
  mutate(
    nest_lip_height = as.numeric(Dist.Lip.To.Ground),
    avg_veg_height = mean(c_across(ends_with(".Avg")), na.rm = TRUE)
  ) %>%
  ungroup()

# Nest height stats
spp<-read.csv(paste0(Dir,"Derived Data/Data_cleaning_notes/nest_veg_fates_merged.csv"))%>%
  #get nests that had veg + nest dimensions collected, remove any records with spp or location issues
  filter(source=="Veg and nest card"&id_edit!=1&duplicate!=1&sp.conflict.flt!=1&unk.code.flt!=1&out.bounds!=1&wrong.site!=1&iso.rec!=1&crd.cnflt.flt!=1)%>%
  select(id,Species,fate) 

dat_nests<-dat%>%
  left_join(spp,by=c("VegPointID"="id"))%>%
  filter(Species%in%c("SALS","SESP","CLRA","NESP","WILL"))#%>%
  #filter(!is.na(nest_lip_height)&nest_lip_height<20)

dat_nests%>%
  summarize(dist=mean(nest_lip_height,na.rm=T))


print(dat_nests%>%
  group_by(Site)%>%
  summarize(nest_lip_height=mean(nest_lip_height,na.rm=T),
            n=n())%>%
    arrange(nest_lip_height),
  n=70)
dat_nests%>%
  group_by(Species)%>%
  summarize(nest_lip_height=mean(nest_lip_height,na.rm=T),
            n=n())%>%
  arrange(nest_lip_height)

hist(dat_nests$nest_lip_height)
ggplot(dat_nests,aes(x=nest_lip_height))+
  geom_histogram(aes(fill=Species))


#veg height stats
  #overall avg
dat%>%
  summarize(dist=mean(avg_veg_height,na.rm=T))
  #overall n
dat%>%
  group_by(Site)%>%
  summarize(avg_veg_height=round(mean(avg_veg_height,na.rm=T)),
            n=n())%>%
  filter(!is.nan(avg_veg_height))%>%
  ungroup()%>%
  summarise(n=sum(n))

print(dat%>%
        group_by(Site)%>%
        summarize(avg_veg_height=round(mean(avg_veg_height,na.rm=T)),
                  n=n())%>%
        filter(!is.nan(avg_veg_height))%>%
        arrange(avg_veg_height),
      n=70)


hist(dat$avg_veg_height)


site_veg<-dat%>%
  group_by(Site)%>%
  summarize(avg_veg_height=mean(avg_veg_height,na.rm=T))

sort(site_veg$avg_veg_height)
hist(site_veg$avg_veg_height)
ggplot(dat,aes(x=avg_veg_height))+
  geom_histogram(aes(fill=site))




library(tidyverse)
library(sf)

## Script goals -------------
# Clean and format the raw SHARP vegetation plot data for analysis (from SHARP point count database).


## Inputs and outputs -------------
# Reads in:
# Vegetation cover data collected within 50-m radius plots downloaded from the SHARP database:
# Data/Survey Database/Rapid_Vegetation_20230303_updated.csv 
# Location information for SHARP vegetation survey plots:
# Data/Survey Database/All_points_attribute_table_20230426.csv 

# Produces:
# Mean percent cover of plants associated with SALS nesting at survey plots:
# Derived Data/Survey_Veg_Model_Datasets/processed_rapid_veg.csv
# Location files for survey plots:
# Derived Data/Nest_veg_locations/survey_veg_locations_clean.shp - point location file
# Derived Data/Nest_veg_locations/survey_veg_buffer15_clean.shp - 15-m buffered location file



dat_path<-"R:/Emily F/Dissertation/01_ch_nest_modeling/"

## 1. Read in vegetation cover data -------------
# rapid vegetation data (percent cover measured within a 50m radius circle)
rapid_dat<-read.csv(paste0(dat_path,"Data/Survey Database/Rapid_Vegetation_20230303_updated.csv"),na.strings=c("",".","NULL","NA"))%>%
  rename(id=BirdPtID)%>%
  mutate(Date=mdy(Date),
         year=as.factor(year(Date)))%>%
  #2023 had not been QA/QC-ed yet 
  filter(year!=2023)



## 2. Add location data to the vegetation plots -------------
rapid_dat<-read.csv(paste0(dat_path,"Data/Survey Database/All_points_attribute_table_20230426.csv"))%>%
  rename(id=region_ID)%>%
  dplyr::select("id","Long"="POINT_X","Lat"="POINT_Y")%>%
  right_join(rapid_dat,by="id")%>%
  # remove plots missing location info
  filter(!(is.na(Lat)&is.na(Long)))




## 3. General data tidying -------------
rapid_dat2<-rapid_dat%>%
  ## remove rows that have no data (all NAs) 
  filter(!(if_all(contains(c("Dom","Sp")), ~is.na(.x))))%>%
  ## Select relevant variables (Dont include categorical cover classes here, need to model them differently to account for error):
  dplyr::select(id,Lat, Long, year,Date,Time,
                # dominant plant species names
                DomSp1,DomSp2,DomSp3,DomSp4,DomSp5,DomSp6,DomSp7,DomSp8,DomSp9,DomSp10,
                # dominant plant species percent cover (don't necessarily to sum to 100%)
                Sp1Percent,Sp2Percent,Sp3Percent,Sp4Percent,Sp5Percent,Sp6Percent,Sp7Percent,Sp8Percent,Sp9Percent,Sp10Percent)%>%
  ## remove duplicate records  
  distinct(pick(c("id","year","Date","Time")),.keep_all = TRUE)%>%
  ## if dominant species sum to over 100% adjust all species by a proportional amount to limit them to this cap
  rowwise()%>%
  mutate(total_perc=rowSums(across(contains("Percent")), na.rm=T),
         deduction=ifelse(total_perc>100,total_perc-100,0),
         across(contains("Percent"),~.x-((.x/total_perc)*deduction)))%>%
  ## pick the latest survey within a given year
  # order by descending dates. Duplicate only removes the records after the first occurrence.
  group_by(id,year)%>%
  arrange(desc(Date))
rapid_dat2$latest <- as.numeric(!duplicated(rapid_dat2$id))
rapid_dat2<-  ungroup(rapid_dat2)
rapid_dat2<-mutate(rapid_dat2,doy=yday(ymd(Date)))

# how many repeat annual surveys are there? (182) some of these are duplicate entries.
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

ggplot(t,aes(x=doy,group = as.factor(is_duplicated)))+
  geom_bar(aes(fill=as.factor(is_duplicated)))+
  geom_vline(xintercept=245)+
  geom_vline(xintercept=120)


#Select only the last surveys in each year and remove surveys later than aug and before may
rapid_dat2<-t%>%
  filter(is_duplicated==FALSE&(doy>120&doy<245))


## 4. Format vegetation variables -------------

# a) Aggregate species/cover names
rapid_dat3<-rapid_dat2%>%
  mutate(across(c(DomSp1,DomSp2,DomSp3,DomSp4,DomSp5,DomSp6,DomSp7,DomSp8,DomSp9,DomSp10),
                # focus on species associated with SALS nesting
                ~case_when(grepl("lterniflora-tall",.x)~"alt_tall_pct",
                           grepl("hragmites",.x)~"phrag_pct",
                           grepl("lterniflora-short",.x)~"alt_short_pct",
                           grepl("lterniflora",.x)&!grepl("lterniflora-tall|lterniflora-short",.x)~"alt_pct",
                           grepl("atens",.x)~"patens_pct",
                           grepl("stichlis",.x,)~"distichlis_pct",
                           grepl("gerardii",.x)~"gerardii_pct",
                           grepl("Juncus roemerianus",.x)~"roemerianus_pct", 
                           #Shrubs
                           grepl("Baccharis halimifolia",.x)~"Baccharis_pct",
                           grepl("Iva",.x)~"Iva_pct",
                           is.na(.x)~NA,
                           TRUE~"Other spp")))


# b) Restructure the table to have species names as column names and percentages as the values
# Condense columns with species names and percentages into 1 column for names and 1 column for percents
rapid_dat4<-  pivot_longer(rapid_dat3,cols=contains("Dom"),names_to = "count", values_to = "species")%>%
  dplyr::select(-contains("Percent"))%>%
  mutate(count=sub("DomSp","",count))

rapid_dat5<- pivot_longer(rapid_dat3,cols=contains("Percent"),names_to = "count", values_to = "percent")%>%
  dplyr::select(id,count,percent,year,Date,Time,Lat,Long)%>%
  mutate(count=sub("Percent","",count),
         count=sub("Sp","",count))

# join the species column and percentage columns into one table
rapid_dat6<- left_join(rapid_dat4,rapid_dat5,by=c("id","count","year","Date","Time","Lat","Long"))%>%
  dplyr::select(-count)%>%
  # we aggregated species names, so now we need to sum together the individual percentages within each aggregated name
  group_by(id,year,Date,Lat, Long,Time,species)%>%
  summarise(percent=sum(percent,na.rm=T))%>%
  ungroup()%>%
  # Then pivot wider so each species name is a variable (column) with percent cover in the plot as the values
  pivot_wider(names_from = species,values_from = percent)%>%
  # remove the NA species column (make sure its column 11)
  dplyr::select(-11)


rapid_dat7<-rapid_dat6%>%
  # mark if no common species/communities/cover classes were recorded in a survey
  mutate(sp_pct_available=ifelse(if_all(starts_with(c("alt_","distich","gerard","patens","Iva_","phrag","roem","Bacch")),is.na),0,1),
         # turn all NA's into 0 counts
         across(ends_with("_pct"),
                ~ifelse(is.na(.x),0,.x)))%>%
  # remove surveys without common groups
  filter(sp_pct_available!=0)%>%
  dplyr::select(-sp_pct_available)


## 5. Calculate the mean vegetation cover at each plot between 2011-2022 -------------
# reduces to 1 observation per plot 
rapid_dat8<-rapid_dat7%>%
  mutate(month=month(ymd(Date)))%>%
  # remove any surveys that were done before the start or after the end of the growing season (03-04,10-11) (N=40)
  filter(month>=5&month<=9)%>%
  group_by(id)%>%
  summarise(across(ends_with(c("pct","Lat","Long")),~mean(.,na.rm=T)))



## 6. Write to file -------------
# make into shapefile
veg_pt<-st_as_sf(rapid_dat8,coords=c("Long","Lat"),crs="EPSG:4269")%>%
  st_transform("EPSG:26918")

# and buffer points
veg_buff<-veg_pt%>%
  cbind(rapid_dat8%>%dplyr::select(Lat))%>%#add back latitude because we will need this as a predictor variable when predicting nesting habitat at veg plots later on
  st_buffer(15)

st_write(veg_pt,paste0(dat_path,"Derived Data/Nest_veg_locations/survey_veg_locations_clean.shp"),delete_layer = T)

st_write(veg_buff,paste0(dat_path,"Derived Data/Nest_veg_locations/survey_veg_buffer15_clean.shp"),delete_layer = T)

# and csv file to retain variable names
write.csv(st_drop_geometry(veg_buff),paste0(dat_path,"Derived Data/Survey_Veg_Model_Datasets/processed_rapid_veg.csv"),row.names = F)
