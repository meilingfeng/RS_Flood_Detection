# very imbalanced, sample similar number of dry observations as flooded
# Remove samples from the sites with the most observations
# sample until they reach the average number of observations per site
# Do 60% ratio of dry to flooded so its more balanced but not dropping too many samples

#add row ids to help with filtering out the rows to remove
hls_join<-hls_join%>%
  mutate(id=row_number())
pal_join<-pal_join%>%
  mutate(id=row_number())
sent_join<-sent_join%>%
  mutate(id=row_number())
station_join<-station_join%>%
  mutate(id=row_number())

#load function to do the balancing
source("C:/Users/mefen/OneDrive/Documents/Github/UConn_Dissertation/CH2_RS_Flood_Detection/Functions/Balance.Max.Sites.R")
hls_remove<-Balance.Max.Sites(hls_join)
hls_join_dry_subset<-hls_join%>%
  filter(flooded==0&(!id%in%hls_remove$id))
hls_join_balanced<-hls_join%>%
  filter(flooded==1)%>%
  rbind(hls_join_dry_subset)
hls_join_balanced%>%filter(flooded==1)%>%nrow()/hls_join_balanced%>%nrow()# check prevalence of floods


sent_remove<-Balance.Max.Sites(sent_join)
sent_join_dry_subset<-sent_join%>%
  filter(flooded==0&(!id%in%sent_remove$id))
sent_join_balanced<-sent_join%>%
  filter(flooded==1)%>%
  rbind(sent_join_dry_subset)
sent_join_balanced%>%filter(flooded==1)%>%nrow()/sent_join_balanced%>%nrow()# check prevalence of floods


station_remove<-Balance.Max.Sites(station_join)
station_join_dry_subset<-station_join%>%
  filter(flooded==0&(!id%in%station_remove$id))
#continue to subset the station data to equal proportions because the dataset is so large
station_join_dry_subset<- station_join_dry_subset[sample(nrow(station_join_dry_subset), size = nrow(station_join[station_join$flooded==1,])), ]
station_join_balanced<-station_join%>%
  filter(flooded==1)%>%
  rbind(station_join_dry_subset)
station_join_balanced%>%filter(flooded==1)%>%nrow()/station_join_balanced%>%nrow()# check prevalence of floods

ggplot(station_join_balanced, 
       aes(x=site))+
  geom_bar()

# Palsar and the comparison datasets are very imbalanced. Address in the RF building step and avoid throwing out most of the data

