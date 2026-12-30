library(tidyverse)
#function to detect date format
detect_format <- function(x) {
  x <- str_squish(x)
  
  # Extract date and time parts
  date_part <- sub(" .*", "", x)
  time_part <- sub(".* ", "", x)
  
  # Detect date style
  if (all(grepl("^\\d{4}-\\d{2}-\\d{2}$", date_part))) {
    date_style <- "ymd"
  } else if (all(grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", date_part))) {
    date_style <- "mdy"
  } else {
    stop("Unknown date format in file")
  }
  
  # Detect seconds
  if (all(grepl("^\\d{1,2}:\\d{2}:\\d{2}$", time_part))) {
    time_style <- "HMS"
  } else if (all(grepl("^\\d{1,2}:\\d{2}$", time_part))) {
    time_style <- "HM"
  } else {
    stop("Unknown time format in file")
  }
  
  paste(date_style, time_style)
}