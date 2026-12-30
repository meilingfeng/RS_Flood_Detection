# Add tide phases to satellite observations based on tide station data
# match satellite and station observations by date-time
pred_dat4[1:3]<-map(pred_dat4[1:3],
                    function(x){
                      station_dt <- station_ind%>%
                        mutate(datetime_station=datetime)%>%
                        dplyr::select(-site,-surf_depth_noaa)%>%
                        as.data.table()
                      
                      sat_dt <- x%>%
                        mutate(datetime_rs=datetime)%>%
                        as.data.table()
                      
                      # setting keys tells data.table to group rows by logger, and within those groups sort by datetime
                      # it also sets logger and datetime as the lookup key for joining
                      setkey(station_dt, logger, datetime)
                      setkey(sat_dt, logger, datetime)
                      
                      return(as.data.frame(station_dt[sat_dt, roll = "nearest"])%>%# returns df with sat dat rows, paired with the nearest tide station row
                               mutate(diff=as.numeric(abs(datetime_rs-datetime_station),units="mins"))%>%
                               # remove datetime joins that are more than 15 minutes apart 
                               filter(diff<=15)%>%
                               ungroup()%>%
                               dplyr::select(-datetime_station,-datetime_rs,-diff)
                      )
                    }
)

