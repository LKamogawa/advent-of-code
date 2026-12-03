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

# Part two
current_waypoint <- waypoints[[1]]
test <- travel_program |> factor(levels = waypoints) |> unique()
rearranged_program <- NULL

for (i in 1:length(test)) {
  further_element <- (as.integer(test) - as.integer(factor(current_waypoint, levels = waypoints))) %% 6L
  further_element[further_element == 0] <- 6L
  pos <- match(max(further_element), further_element)
  rearranged_program <- c(rearranged_program, as.character(test[pos]))
  current_waypoint <- as.character(test[pos])
  test <- test[test != as.character(test[pos])]
}

travel_program <- travel_program[order(match(travel_program, rearranged_program))]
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

