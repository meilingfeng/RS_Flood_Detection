if(!file.exists(paste0(Dir,"/Outputs/HLS_timeseries/Processed_TimeSeries/bps_all_HLS_bands_clear.csv"))){
  # First process the nests
  states<- c("ME","NH","MA","RI","CT","NY","NJ","DE","VA")#MD doesn't have nest observations?
  nests_all_bands_clear<-list()
  for(s in 1:length(states)){
    #read in nest - band data
    nests_all_bands<-do.call('rbind',
                             map(list.files(path=paste0(Dir,"/Outputs/HLS_timeseries/allstates_hls_bands_2016_2024"), pattern = paste0("^",states[s],"_nests_all_HLS_bands_row"),full.names = T),
                                 read.csv)) 
    # read in secondary files with missed sites
    nests_all_bands2<-do.call('rbind',
                              map(list.files(path=paste0(Dir,"/Outputs/HLS_timeseries/allstates_hls_bands_2016_2024"), pattern = paste0("^",states[s],"_nests_all_HLS_bands2"),full.names = T),
                                  read.csv)) 
    # combine files into one dataframe
    if(length(nests_all_bands2)>0){
      nests_all_bands<-rbind(nests_all_bands,nests_all_bands2)
    }
    rm(nests_all_bands2)
    
    nests_all_bands_clear[[s]]<-nests_all_bands%>%
      rowwise()%>%
      # Unpack the bit coded QA information
      mutate(bit_str = paste(as.integer(intToBits(FMask)), collapse=""),
             # flag pixels that are clouds, cloud dilation, or cloud shadow
             cloud_shadow=ifelse(substr(bit_str, 2, 2) == '1'|substr(bit_str, 3, 3) == '1'|substr(bit_str, 4, 4) == '1',1,0),
             # exclude clear pixels with high aerosol levels (bit code "11")
             clear=ifelse(substr(bit_str, 7, 8) == '01'|substr(bit_str, 7, 8) == '00'|substr(bit_str, 7, 8) == '10',1,0), 
             # flag pixels that are water
             water=ifelse(substr(bit_str, 6, 6) == '1',1,0))%>%
      #remove cloud/dilation, cloud shadow, and high aerosol pixels
      ungroup()%>%
      filter(cloud_shadow==0&clear==1)%>%
      filter(!is.na(FMask))
    
  }
  
  
  # then process the background locations
  states2<- c("ME","NH","MA","RI","CT","NY","NJ","DE","MD","VA")
  bps_all_bands_clear<-list()
  for(s in 1:length(states2)){
    #read in bp - band data
    bps_all_bands<-do.call('rbind',
                           map(list.files(path=paste0(Dir,"/Outputs/HLS_timeseries/allstates_hls_bands_2016_2024"), pattern = paste0("^",states2[s],"_bps_all_HLS_bands_row"),full.names = T),
                               read.csv)) 
    
    bps_all_bands_clear[[s]]<-bps_all_bands%>%
      rowwise()%>%
      # Unpack the bit coded QA information
      mutate(bit_str = paste(as.integer(intToBits(FMask)), collapse=""),
             # flag pixels that are clouds, cloud dilation, or cloud shadow
             cloud_shadow=ifelse(substr(bit_str, 2, 2) == '1'|substr(bit_str, 3, 3) == '1'|substr(bit_str, 4, 4) == '1',1,0),
             # exclude clear pixels with high aerosol levels (bit code "11")
             clear=ifelse(substr(bit_str, 7, 8) == '01'|substr(bit_str, 7, 8) == '00'|substr(bit_str, 7, 8) == '10',1,0), 
             # flag pixels that are water
             water=ifelse(substr(bit_str, 6, 6) == '1',1,0))%>%
      #remove cloud/dilation, cloud shadow, and high aerosol pixels
      ungroup()%>%
      filter(cloud_shadow==0&clear==1)%>%
      filter(!is.na(FMask))
    
  }
  
  nests_all_bands_clear_full<-do.call('rbind', nests_all_bands_clear)
  bps_all_bands_clear_full<-do.call('rbind', bps_all_bands_clear)
  write.csv(nests_all_bands_clear_full,paste0(Dir,"/Outputs/HLS_timeseries/Processed_TimeSeries/nests_all_HLS_bands_clear.csv"),row.names=F)
  write.csv(bps_all_bands_clear_full,paste0(Dir,"/Outputs/HLS_timeseries/Processed_TimeSeries/bps_all_HLS_bands_clear.csv"),row.names=F)
}else{
  bps_all_bands_clear_full<-read.csv(paste0(Dir,"/Outputs/HLS_timeseries/Processed_TimeSeries/bps_all_HLS_bands_clear.csv"))
  nests_all_bands_clear_full<-read.csv(paste0(Dir,"/Outputs/HLS_timeseries/Processed_TimeSeries/nests_all_HLS_bands_clear.csv")) 
}


## check that these R extractions are the same as the GEE extractions
SALS_ts<-read.csv(paste0(Dir,"/Outputs/HLS_timeseries_SALS_nests_bp_30m2.csv"))
SALS_ts<-SALS_ts%>%
  select(-system.index,-.geo)

SALS_ts_sub<-SALS_ts%>%
  mutate(Date=ymd(gsub("_","-",Date)),
         Year=year(Date))%>%
  filter(id=="DI20SALS009",
         Year<2022)
nests_ts_sub<-nests_all_bands_clear_full%>%
  mutate(Date=ymd(Date),
         Year=year(Date))%>%
  filter(nest_id=="DI20SALS009",
         Year<2022)

ggplot()+
  geom_line(data=SALS_ts_sub,aes(x=ymd(gsub("_","-",Date)), y=NIR_min),color="red")+
  geom_line(data=SALS_ts_sub,aes(x=ymd(gsub("_","-",Date)), y=NIR_max),color="pink")+
  geom_line(data=SALS_ts_sub,aes(x=ymd(gsub("_","-",Date)), y=NIR_mean),color="firebrick")+
  geom_line(data=nests_ts_sub,aes(x=ymd(Date), y=NIR*(0.0001)),color="blue")