set.seed(123)
# first make a task to feed to tuneranger with the mlr package
task<-makeClassifTask(data=dat_train%>%dplyr::select(-NDVI),target="flooded")
# then tune- returns mean of best 5 % of the results
estimateTimeTuneRanger(task, num.trees = 500, num.threads = 2, iters = 70)
res = tuneRanger(task, 
                 measure = list(multiclass.brier), 
                 tune.parameters=c("mtry"),
                 num.trees = 500, num.threads = 2, iters = 70, save.file.path = NULL) 

rf<-ranger(formula =  factor(flooded, levels=c(0,1)) ~ ., 
           data = dat_train%>%dplyr::select(-NDVI),
           importance = "permutation",
           probability = TRUE,
           replace = TRUE, 
           # mtry=res[["recommended.pars"]][["mtry"]],# number of variables to select for each tree
           # min.node.size = res[["recommended.pars"]][["min.node.size"]],# min number of observations in each terminal node
           sample.fraction = c(detection_freq, detection_freq))# proportion of observations to select for each tree