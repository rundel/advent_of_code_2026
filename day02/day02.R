library(tidyverse)

get_state = function(start) {
  s = "roygbv" |> str_split("") |> unlist()
  i = which(s == start)

  if (start == "v")
    return(s)

  c(s[(i+1):length(s)], s[seq_len(i)])
}

#d = read_lines("day02/test.txt") |> 
d = read_lines("day02/input.txt") |> 
  str_split("")


for(i in seq_along(d)) {
  x = d[[i]]

  map2_int(c("r", x[-length(x)]), x, \(x,y) which(get_state(x) == y) ) |>
    sum() |>
    print()
}

## Task 2

s = "roygbv" |> str_split("") |> unlist() 

states = s |> map(get_state) |> set_names(s) |>
  map(\(x) set_names(seq_along(x),x))

#d = read_lines("day02/test2.txt") |> 
d = read_lines("day02/input.txt") |> 
  str_split("")

for (k in seq_along(d)) {

  avail = d[[k]]
  cur = "r"
  n = 0

  for (i in seq_along(avail)) {
    poss = states[[cur]][avail]
    j = which.max(poss)
    n = n + poss[j]
    cur = avail[j]
    avail = avail[-j]
  }
  print(n)
}
