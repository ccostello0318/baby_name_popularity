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

rank_baby_names <- function(baby_names) {
  result <- baby_names |>
    group_by(year, sex) |>
    mutate(
      popularity_rank = if_else(
        !is.na(popularity_of_100000),
        dense_rank(desc(popularity_of_100000)),
        NA_integer_
      )
    ) |>
    ungroup()
  
  return(result)
}

is_of_top_rank <- function(baby_names, rank) {
  if (rank < 1) {
    stop("Rank must be at least one.")
  }
  if (rank != as.integer(rank)) {
    stop("Rank must be an integer.")
  }
  if (!("popularity_rank" %in% names(baby_names))) {
    stop("Popularity rank column does not exist. Did you mean to call rank_baby_names first?")
  }
  
  column_name <- paste0("is_top_", rank)
  
  baby_names <- baby_names |>
    mutate(
      !!column_name := !is.na(popularity_rank) &
        popularity_rank <= rank
    )
  
  return(baby_names)
  
}
