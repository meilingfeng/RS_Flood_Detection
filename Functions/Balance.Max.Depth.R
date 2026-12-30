# Function to balance number of observations across indundation depths and veg types
# Remove samples from the depth/veg groups with the most observations
# sample until they reach the 25th percentile of observations per group above 0 depth
# (means 75% of the positive flood depth groups should be standardized) OR 10 observations, whichever is higher
# Do 60% ratio of dry to flooded so its more balanced but not dropping too many samples


Balance.Max.Depth<-function(data){
  # 1) get observation counts per group
  counts<-data%>%
    group_by(NDVI,surf_depth_cap)%>%
    summarise(count=n())%>%
    ungroup()
  
  # 2) get number of observations to remove to balance to mean or 10 obs
  min_n<-as.numeric(quantile(counts[counts$surf_depth_cap>0&counts$count>5,]$count,probs=0.5))
  if(min_n<10){
    min_n<-10
  }
  to_remove<-counts%>%
    mutate(remove_n=count-min_n,
           # if groups have less than 10 observations, don't remove any data 
           remove_n=ifelse(remove_n<0,0,remove_n))

  # 3) start removing data for groups that have data to thin 
  if(sum(to_remove$remove_n)>0){ 
    # 3 a) select groups above the balanced count
  groups_to_balance<-to_remove%>%
    filter(remove_n>0)
  
    # 3 b) start selecting rows to remove
      # object to hold the observations to remove
remove<-list()
      # select by group and add to "remove" list object
for(i in 1:nrow(groups_to_balance)){
    set.seed(123)
    remove[[i]]<- data %>%
      filter(ndvi_2==groups_to_balance$ndvi_2[i] & surf_depth==groups_to_balance$depth_5cm[i]) %>%
      slice_sample(n = groups_to_balance$remove_n[i])
    
    }
#combine rows to remove across groups
rows_to_remove<-do.call('rbind',remove)
return(rows_to_remove)
  }else{
    
# if dataset does not have any groups that need thinning (small samples like PALSAR2), dont return any rows to thin
rows_to_remove<-data[0,]
return(rows_to_remove)
  }
}

