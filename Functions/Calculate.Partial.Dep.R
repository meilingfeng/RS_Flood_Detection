# function to calculate partial dependence for a single predictor
Calculate.Partial.Dep <- function(predictor, model,
                         data, x_res = 25, n = 1000) {

  # create prediction grid using quantiles of focal predictor
  x_grid <- quantile(data[[predictor]],
                     probs = seq(from = 0, to = 1, length = x_res),
                     na.rm = TRUE)
  # remove duplicates
  x_grid <- x_grid[!duplicated(signif(x_grid, 5))]
  x_grid <- unname(unique(x_grid))
  grid <- data.frame(predictor = predictor, x = x_grid)
  names(grid) <- c("predictor", predictor)
  
  # subsample training data
  n <- min(n, nrow(data))# 1000 rows or all rows in the data if less than 1000
  data <- data[sample(seq.int(nrow(data)), size = n, replace = FALSE), ]
  
  # drop focal predictor from data 
  data <- data[names(data) != predictor]
  # get every combination of the data with each quantile of the focal predictor
  grid <- merge(grid, data, all = TRUE)
  
  # predict flood class
  p <- predict(model, data = grid)#returns model predictions
  
  # summarize
  pd <- grid[, c("predictor", predictor)]
  names(pd) <- c("predictor", "x")
    #get the predictions of the response
  if(inherits(
    try(p$predictions[, 2], silent = TRUE),
    "try-error"
  )){ #if the response is a regression output
  pd$response <- p$predictions 
  }else{ #if the response is a binary output
  pd$response <- p$predictions[, 2]  
  }
  pd <- dplyr::group_by(pd, predictor, x)%>%
    dplyr::summarise(response = mean(response, na.rm = TRUE),
                     .groups = "drop")
  
  return(pd)
}