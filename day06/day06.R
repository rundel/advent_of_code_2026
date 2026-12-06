library(tidyverse)

#d = read_lines("day06/test.txt") |> 
d = read_lines("day06/input.txt") |> 
  str_split(" ") |>
  unlist()

adj = tibble(d=d) |>
  mutate(
    d = str_split(d,"-"),
    from = map_chr(d, 1),
    to = map_chr(d,2) |> str_split(",")
  ) |>
  unnest_longer(to) |>
  select(-d)
  
library(igraph)

g = graph_from_data_frame(adj, FALSE)

t = igraph::distances(g) |> as.matrix()

rowMeans(t) |> which.min()


plot(g, layout = layout_on_grid(g, width = 41), vertex.shape = "none",)



## Task 2

find = 2026
ids = c(1,2,3)

coords = layout_on_grid(g, width = 41)

idx = map_int(ids, \(x) which(names(V(g)) == x))
pidx = which(names(V(g)) == find)

gd = distances(g) |> as.matrix()

cur = gd[idx, pidx]

target = matrix(c(
  47, 30,
  29, 59,
  56, 35 
), ncol = 2, byrow = TRUE)


expand_grid(
  x = -100:100,
  y = -100:100
) |>
  rowwise() |>
  mutate(
    dist_match = map2_lgl(
      x, y, 
      ~ all(c(abs(x-target[,1]) + abs(y-target[,2])) == cur)
    )
  ) |>
  filter(dist_match)
