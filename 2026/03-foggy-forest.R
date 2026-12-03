# R 4.6.1
library(stringr) # 1.6.0
library(dplyr) # 1.2.1
library(tidyr) # 1.3.2

input <- scan(file = "2026/03-input.txt", what = character())
dim <- length(input)
grid <- str_split_fixed(input, "", dim)

# Part One
trees_indices <- 
  which(grid == "#", arr.ind = TRUE) |> 
  array2DF() |> 
  pivot_wider(names_from = 2, values_from = 3) |> 
  rename(tree = 1)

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
