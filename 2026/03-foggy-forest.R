# R 4.6.1
library(stringr) # 1.6.0
library(dplyr) # 1.2.1
library(tidyr) # 1.3.2
library(purrr) # 1.2.2

input <- scan(file = "2026/03-input.txt", what = character())
dim <- length(input)
grid <- str_split_fixed(input, "", dim)

trees_indices <- 
  which(grid == "#", arr.ind = TRUE) |> 
  array2DF() |> 
  pivot_wider(names_from = 2, values_from = 3) |> 
  rename(tree = 1)

# Part One
total_squares <- 0L

for (i in 1:nrow(trees_indices)) {
  squares <- 0L
  for (edge in 1:(dim - 1L)) {
    square_vertex_candidates <- 
      trees_indices |> 
      slice_tail(n = nrow(trees_indices) - i + 1) |> 
      mutate(
        vertex_candidates = case_when(
          row == pull(trees_indices[i,2]) & col == pull(trees_indices[i,3]) ~ TRUE,
          row == pull(trees_indices[i,2] + edge) & col == pull(trees_indices[i,3]) ~ TRUE,
          row == pull(trees_indices[i,2]) & col == pull(trees_indices[i,3] + edge) ~ TRUE,
          row == pull(trees_indices[i,2] + edge) & col == pull(trees_indices[i,3] + edge) ~ TRUE,
          .default = FALSE
        )
      ) |> 
      filter(vertex_candidates)
    
    squares <- squares + (nrow(square_vertex_candidates) %/% 4)
  }
  
  total_squares <- total_squares + squares
}

total_squares

# Part Two
total_squares <- 0L
list_total_squares <- NULL
trees_indices2 <- trees_indices |> arrange(row)

for (i in 1:nrow(trees_indices2)) {
  squares <- 0L
  
  # t2t stands for tree-to-tree
  t2t_data <- 
    trees_indices2 |>
    slice_tail(n = nrow(trees_indices2) - i + 1) |> 
    mutate(
      t2t_distance_squared = (pull(trees_indices2[i,2]) - row)^2 + (pull(trees_indices2[i,3]) - col)^2, 
      has_doubled_distance = (t2t_distance_squared * 2) %in% t2t_distance_squared
    )
  
  list_square_trees <-
    t2t_data |> 
    mutate(n = n(), .by = t2t_distance_squared) |> 
    filter(n > 1 & t2t_distance_squared <= (max(t2t_data$t2t_distance_squared) / 2) & has_doubled_distance == TRUE) |> 
    pivot_wider(names_from = t2t_distance_squared, values_from = tree) |> 
    select(!c(1:4)) |> 
    as.list() |> 
    lapply(function(l) {
      l[!is.na(l)] |> 
        combn(2, simplify = FALSE, function(twin_trees) {
          initial_tree <- t2t_data |> filter(t2t_distance_squared == 0) |> select(!has_doubled_distance)
          adjacent_trees <- t2t_data |> filter(tree %in% twin_trees) |> select(!has_doubled_distance)
          
          opposite_tree_candidates <- 
            t2t_data |> 
            filter(t2t_distance_squared == unique(adjacent_trees$t2t_distance_squared) * 2) |> 
            pull(tree)
          
          opposite_tree <- map(opposite_tree_candidates, function(tree_candidate) {
            tree_candidate_data <- trees_indices2 |> filter(tree == tree_candidate)
            
            tree_indices3 <- 
              trees_indices2 |> 
              mutate(t2t_distance_squared = (tree_candidate_data$row - row)^2 + (tree_candidate_data$col - col)^2)
            
            tree_candidate_adjacents <- 
              tree_indices3 |> 
              filter(t2t_distance_squared == unique(adjacent_trees$t2t_distance_squared) & tree %in% adjacent_trees$tree)
            
            if (identical(tree_candidate_adjacents$tree, adjacent_trees$tree))
              tree_indices3 |> filter(tree == tree_candidate)
            else
              return(tibble())
          }) |> 
            list_rbind()
          
          rbind(initial_tree, adjacent_trees, opposite_tree) |> distinct()
        })
    }) |> 
    list_flatten()
  
  if (length(list_square_trees) != 0) {
    tree_code <- t2t_data |> filter(t2t_distance_squared == 0) |> pull(tree)
    names(list_square_trees) <- paste(tree_code, names(list_square_trees), sep = "_")
    squares <- lapply(list_square_trees, \(l) if (nrow(l) == 4) l else NA)
    squares <- squares[!is.na(squares)]
    list_total_squares <- c(list_total_squares, squares)
    total_squares <- total_squares + length(squares)
  }
}
  
list_total_squares
total_squares
