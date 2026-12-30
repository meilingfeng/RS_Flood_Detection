# Function to do balancing for imbalanced flood classes
# Remove samples from the sites with the most observations
# sample until they reach the average number of observations per site
# Do 60% ratio of dry to flooded so its more balanced but not dropping too many samples


Balance.Flood.Class<-function(data){
  # 1) get number of dry observations to remove to balance to 60%
  flood_n<-data%>%filter(flooded==1)%>%nrow()
  flood_n_60<-(data%>%filter(flooded==0)%>%nrow())-floor((flood_n*60)/40) 
  
  
  # 2) get observation counts per site
  site_max<-data%>%
    group_by(site)%>%
    summarise(count=n())%>%
    ungroup()
  
  
  # 3) arrange the counts across sites from highest to lowest
  # and only keep those above the average count
  site_avg<-median(site_max$count)
  maxes<-site_max%>%
    distinct(count)%>%
    arrange(desc(count))%>%
    filter(count>site_avg)
  
  
  # 4) object to hold the observations to remove
  remove<-list()
  
  
  # 5) start selecting rows to remove
  ## a) get number of rows to remove to bring the observations per site down to the mean observations per site
  n_to_remove<-floor(maxes$count[1]-site_avg)
  ## b) select dry observations for the sites with the highest number of observations
  drymax_subset<-data%>%filter(flooded==0&site%in%site_max[site_max$count==maxes$count[1],]$site)
  ## c) get the number of sites
  n_groups <- n_distinct(drymax_subset$site)
  ## d) divide the total rows to remove by number of sites
  base_n <- floor(flood_n_60 / n_groups)
  ## e) remove rows
  ### If the total to remove is larger than the number to bring each site to the average, use the latter
  if(base_n > n_to_remove){
    set.seed(123)
    remove[[1]]<- drymax_subset %>%
      group_by(site) %>%
      slice_sample(n = n_to_remove)
    
    # then calculate how much is left to remove
    remain<-flood_n_60-nrow(remove[[1]])
    
    # and repeat with the next highest sites
    
  }
  
  ### If the total to remove is smaller than the number to bring each site to the average, use the prior
  if(base_n<n_to_remove1){
    set.seed(123)
    remove[[1]]<- drymax_subset %>%
      group_by(site) %>%
      slice_sample(n = n_to_remove)
    # then calculate how much is left to remove
    remain<-flood_n_60-nrow(remove[[1]])
  }
  
  
  ### If there are still more rows that need to be removed, go to the next highest site and repeat
  for(i in 2:nrow(maxes)){
    if(remain>0){
      ## a) get number of rows to remove to bring the observations per site down to the mean observations per site
      n_to_remove<-floor(maxes$count[i]-site_avg)
      ## b) select dry observations for the sites with the highest number of observations
      drymax_subset<-data%>%filter(flooded==0&site%in%site_max[site_max$count==maxes$count[i],]$site)
      ## c) get the number of sites
      n_groups <- n_distinct(drymax_subset$site)
      ## d) divide the total rows to remove by number of sites
      base_n <- floor(remain / n_groups)
      ## e) remove rows
      ### If the total to remove is larger than the number to bring each site to the average, use the latter
      if(base_n > n_to_remove){
        set.seed(123)
        remove[[i]]<- drymax_subset %>%
          group_by(site) %>%
          slice_sample(n = n_to_remove)
        
        # then calculate how much is left to remove
        remain<-remain-nrow(remove[[i]])
        
        # and repeat with the next highest sites
        
      }
      
      ### If the total to remove is smaller than the number to bring each site to the average, use the prior
      if(base_n<n_to_remove){
        set.seed(123)
        remove[[i]]<- drymax_subset %>%
          group_by(site) %>%
          slice_sample(n = n_to_remove)
        # then calculate how much is left to remove
        remain<-remain-nrow(remove[[i]])
      }
      
    }
    
    ### If there are no more rows that need to be removed, stop the loop
    if (remain<0) {
      cat("Target reached on iteration", i,
          ". At ",
          100*(((data%>%filter(flooded==0)%>%nrow())-nrow(rows_to_remove))/sum(flood_n,((data%>%filter(flooded==0)%>%nrow())-nrow(rows_to_remove)))),
          "%","\n")
      rows_to_remove<-do.call('rbind',remove)
      return(rows_to_remove)
      break
    }
    
    ### If we cant meet the number of rows that need to be removed by just subsampling the sites with the most rows,
    #print how close we got
    if(i==nrow(maxes)){
      rows_to_remove<-do.call('rbind',remove)
      cat("Target not reached. ", 
          100*(((data%>%filter(flooded==0)%>%nrow())-nrow(rows_to_remove))/sum(flood_n,((data%>%filter(flooded==0)%>%nrow())-nrow(rows_to_remove)))),
          "% rather than 60%", "\n")
      return(rows_to_remove)
    }
  }
}