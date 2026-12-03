# R 4.6.2
library("stringi") # 1.8.9

input <- readLines(con = "2026/02-input.txt")

# Part one
waypoints <- stri_split_boundaries(str = "roygbv", type = "character", simplify = TRUE)
travel_program <- stri_split_boundaries(str = input, type = "character", simplify = TRUE)
current_waypoint <- waypoints[[1]]
total_distance <- 0L

for (destination in travel_program) {
  travel_distance <- 
    if (current_waypoint == destination) {
      6L
    } else {
      (as.integer(factor(destination, levels = waypoints)) - as.integer(factor(current_waypoint, levels = waypoints))) %% 6L
    }
  
  total_distance <- total_distance + travel_distance
  current_waypoint <- destination
}

total_distance
