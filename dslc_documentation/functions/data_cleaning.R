library(tidyverse)

collect_baby_names <- function(dir = "data/") {
  
  years <- 1880:2025
  
  baby_names <- lapply(years, function(year) {
    
    file <- file.path(dir, paste0("yob", year, ".txt"))
    
    data <- read.csv(
      file,
      header = FALSE,
      col.names = c("name", "sex", "births")
    )
    
    # Calculate popularity separately for each sex
    data$popularity_of_100000 <- ave(
      data$births,
      data$sex,
      FUN = function(x) x / sum(x) * 100000
    )
    
    data
    
  })
  
  names(baby_names) <- years
  
  return(baby_names)
}

combine_baby_names <- function(baby_names) {
  
  baby_names_long <- bind_rows(
    baby_names,
    .id = "year"
  ) |>
    mutate(year = as.integer(year)) |>
    complete(
      name,
      sex,
      year,
      fill = list(
        births = NA,
        popularity_of_100000 = NA
      )
    ) |>
    arrange(sex, name, year)
  
  return(baby_names_long)
}
