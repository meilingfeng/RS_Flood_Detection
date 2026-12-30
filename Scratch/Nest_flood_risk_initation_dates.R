# 3. Calculate flood risk at nest locations
First, gather information about nest fates. The SHARP nest fate protocol defines criteria for classifying categorical nest fates, the factor that determined the "completion" of the nest, and quantitative fates, information about the factors that determined the fates of each individual in the nest (Elphick and Field, 2013). Since our spectral hypotheses focus on flood severity at a nest location, we will select nests that were categorized as successful at fledging at least one young or failed due to flooding, i.e., experienced a flooding event resulting in all remaining individuals in the nest to be lost, to remove noise from any other processes influencing reproductive success such as predation.

Including other nest fates such as depredation to distinguish all nest locations that experienced reproductive failure or all locations without flooding failure may introduce noise into relationships focused on flood risk. For instance, it is possible nests that were predated were simply lost before they could experience a fatal flood event, so considering them free of flood risk would be inaccurate. It is also inaccurate to consider all predated and flooded nests with equal flood risk. 

From the successful and flood-failed nests, we will consider two nest fate responses. The categorical nest fate, success or failure due to flooding, will be used to distinguish the probability of flood-failure and quantitative nest fate, proportion of individuals in the nest lost to flooding, will be used to distinguish the severity of this flood risk to nesting success (a continuous measure of fitness loss due to flooding).
```{r}
# Calculate nest initiation dates and nest flood risk
#---------------------------------------------------------------------
# a) get dates of completion for each nest
nest_discovery<-read.csv(paste0(Dir,"/Inputs/Nests/Nest_Monitoring_Feb25.csv"))%>%
  filter(Visit.Date!="")%>%
  rename(id=SHARP.Nest)%>%
  arrange(id,Visit.Date)%>%
  group_by(id)%>%
  summarise(across(starts_with(c("Visit.Date","Eggs","Nestlings","Chick.Age")),first))%>%
  dplyr::select(-Eggs.Warm)

# b) get total eggs observed at the nest (maxeggs) and calc flood risk variables
fates<-read.csv(paste0(Dir,"Inputs/Nests/NestFates_2001-2024.csv"),na.strings=c("","NOT REC","NA"))%>%
  distinct(SHARPNestID,.keep_all = T)%>%
  #select and format variables
  dplyr::select("id"="SHARPNestID","UltimateNestFate","FirstEggDate"="EstFirstEggDate",
                "maxeggs"="MaxNumEggs","NumFledged",
                "NumEggsFloodedInNest","NumEggsFloodedFromNest","NumEggsFloodedMissing",
                "NumChicksFlooded","NumChicksFloodedMissing",
                "NumEggsDepredated", "NumEggsDepredatedMissing","NumChicksDepredated","NumChicksDepredatedMissing")%>%
  mutate(across(c("NumEggsFloodedInNest","NumEggsFloodedFromNest","NumEggsFloodedMissing",
                  "NumChicksFlooded","NumChicksFloodedMissing","maxeggs","NumFledged",
                  "NumEggsDepredated", "NumEggsDepredatedMissing","NumChicksDepredated","NumChicksDepredatedMissing"),
                as.numeric))%>%
  # Add nest identifying columns
  mutate(Year=as.numeric(paste0("20",substr(id,start=3,stop=4))),
         #add site names
         site=substr(id,start=1,stop=2),
         #add nest number
         nest_num=as.numeric(substr(id,(nchar(id)-2),nchar(id))))%>%
  # Format fate response variables
  rowwise()%>%
  # 1. proportion nestlings lost to flooding
  mutate(flooded_n=sum(c(NumEggsFloodedInNest,NumEggsFloodedFromNest,NumEggsFloodedMissing,
                         NumChicksFlooded,NumChicksFloodedMissing),na.rm = T),
         flooded_prop=round(flooded_n/maxeggs,2),
         dry_n=maxeggs-flooded_n,
         # 2. Probability nest failed/was successful in general
         fate=case_when(
           UltimateNestFate%in%c("FLEDGED")~1,
           UltimateNestFate%in%c("DEPREDATED","FLOODED","FLOODED/DEPREDATED","NEVER HAD EGGS","NEVER HAD","FAIL UNKNOWN")~0,
           TRUE~NA),
         # 3. Probability nest failed due to flooding
         flooded_fate=ifelse(UltimateNestFate%in%c("FLOODED","FLOODED/DEPREDATED"),1,0),
         # if the cause of failure is unknown, don't know what happened to the last eggs- cant say it was/was not flooded
         flooded_fate=ifelse(UltimateNestFate=="FAIL UNKNOWN", NA, flooded_fate),
         flooded_prop=ifelse(UltimateNestFate=="FAIL UNKNOWN", NA, flooded_prop))%>%
  ungroup()%>%
  select(id, maxeggs, Year, site, nest_num, flooded_prop, flooded_n, dry_n, fate, flooded_fate)%>%
  #remove nests with NA for ultimate nest fate- dont know what happened to the last eggs
  filter(!is.na(fate))
#set Inf, Nan, and higher than 1 proportion flooded values- data errors (flooded eggs greater than total reported eggs)
fates$flooded_prop[(is.nan(fates$flooded_prop)|fates$flooded_prop>1|fates$flooded_prop=="Inf")]<-NA
fates$flooded_n[(is.nan(fates$flooded_prop)|fates$flooded_prop>1|fates$flooded_prop=="Inf")]<-NA
fates$dry_n[(is.nan(fates$flooded_prop)|fates$flooded_prop>1|fates$flooded_prop=="Inf")]<-NA


# c) get lat and long from cleaned nest location data
nest_locations<-st_read(paste0(Dir,"Inputs/Nests/nest_locations_01_29_25.shp"))%>%
  dplyr::mutate(latitude = sf::st_coordinates(.)[,2],
                longitude = sf::st_coordinates(.)[,1])%>%
  dplyr::select(id,latitude,longitude)


# d) join all nest information. Want the nests with spectral data and nest fates
nest_dat<-sals_ps_ind%>%
  rename(satellite_year=Year,
         satellite_date=Date)%>%
  select(-site)%>%
  left_join(st_drop_geometry(nest_locations),by="id")%>%
  left_join(fates,by="id")%>%
  left_join(nest_discovery,by="id")%>%
  filter(!is.na(fate))


# d) replace all missing chick age, egg, and nestling count values with 0
nest_dat2<-nest_dat%>%
  mutate(across(starts_with(c("Egg","Nestling","Chick")),
                function(x){
                  as.numeric(ifelse(x%in%c("","NOT REC","na")|is.na(x),0,x))
                }))

# e) mark at what stage a nest was found (eggs, chicks, or neither)
nest_dat3<-nest_dat2%>%  
  mutate(discovery_status=case_when(
    #When there are some but not all eggs in the nest on the discovery date
    Eggs>0&Eggs<maxeggs~"laying",
    #When there are nestlings on the discovery date
    Nestlings>0~"hatched",
    #When the nest was discovered during incubation
    Nestlings==0&Eggs>=maxeggs&Eggs!=0~"incubation",
    #When the nest was discovered during nest construction
    Nestlings==0&Eggs==0&maxeggs>0~"construction",
    #When there were no eggs or nestlings observed in the nest when discovered or monitored (inactive)
    Nestlings==0&Eggs==0&maxeggs==0~"inactive"))


# f) calculate nest initiation dates (first egg date)
nest_dat4<-nest_dat3%>%
  rowwise()%>%
  mutate(
    # calculate chick age for nests found during hatching
    max_age=as.numeric(max(c_across(contains("Chick.Age")),na.rm = T)),
    initiation_date=case_when(
      # for nests discovered during laying, subtract 1 day per egg to get first egg date
      discovery_status=="laying"~mdy(Visit.Date)-(Eggs),
      # for nests discovered during hatching, subtract age of chicks, an 11 day incubation period (exclusive of hatch day), and 1 day per egg to get first egg date
      discovery_status=="hatched"~mdy(Visit.Date)-(max_age+11+Eggs+Nestlings),
      # for nests discovered under construction, assign the discovery date as the initiation date
      discovery_status=="construction"~mdy(Visit.Date),
      # for inactive nests or nests discovered during incubation, assign visit date as initiation date
      discovery_status%in%c("incubation","inactive")~mdy(Visit.Date))
  )%>%
  ungroup()


# for nests discovered during incubation, assign them the average time between initiation and discovery, per site and year 
# (to account for dependency on crew)
avg_discovery_time<-nest_dat4%>%
  filter(!discovery_status%in%c("incubation","inactive"))%>%
  mutate(disc_time=interval(ymd(initiation_date),mdy(Visit.Date))%/%days(1))%>%
  group_by(site,Year)%>%
  summarise(avg_disc_time=floor(mean(disc_time)))%>%
  ungroup()

nest_dat5<-left_join(nest_dat4,avg_discovery_time,by=c("site","Year"))%>%
  filter(!is.na(avg_disc_time))%>%
  mutate(initiation_date2=ifelse(discovery_status%in%c("incubation","inactive"),ymd(initiation_date)-avg_disc_time,ymd(initiation_date)),
         initiation_date2=as_date(initiation_date2))
# any nests found during incubation that do not have a site x year average, just back count the number of eggs like the "laying" observations
nest_dat6<-left_join(nest_dat4,avg_discovery_time,by=c("site","Year"))%>%
  filter(is.na(avg_disc_time))%>%
  mutate(initiation_date2=ymd(initiation_date)-(Eggs+4))

nest_dat7<-rbind(nest_dat5,nest_dat6)%>%
  ungroup()%>%
  dplyr::select(id, nest_date=initiation_date2, nest_year=Year, site, nest_num, flooded_fate, flooded_prop, flooded_n, dry_n, fate, longitude, latitude, satellite_date, Time, satellite_year, bp, datetime, contains(c("WI","TC","NDVI","FLATS")))

```