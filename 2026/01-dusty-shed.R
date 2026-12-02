# R 4.6.1
library(dplyr) # 1.2.1

input <- read.table(file = "2026/01-input.txt", col.names = "ID")

# Part one
input |> 
  summarise(n = n(), .by = "ID") |> 
  slice_max(n, n = 3) |> 
  pull(var = "ID") |> 
  prod()

#Part two
input |> 
  summarise(n = n(), .by = "ID") |> 
  slice_min(n, n = 3) |> 
  pull(var = "ID") |> 
  prod()
