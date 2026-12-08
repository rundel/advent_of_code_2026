library(tidyverse)

#d = read_lines("day07/test.txt") |> 
d = read_lines("day07/input.txt") |> 
  unlist()

is_at = d |> str_subset("is at") |>
  str_split(" is at |,") |>
  (\(x) do.call(rbind, x))() |>
  as.data.frame() |>
  set_names(c("id", "x", "y")) |>
  mutate(
    x = as.numeric(x), y = as.numeric(y)
  )

from = d |> str_subset("from") |>
  str_split(" is |,| from ") |>
  (\(x) do.call(rbind, x))() |>
  as.data.frame() |>
  set_names(c("id", "dx", "dy", "from")) |>
  mutate(dx = as.numeric(dx), dy = as.numeric(dy))

between = d |> str_subset("between") |>
  str_split(" is between | and ") |>
  (\(x) do.call(rbind, x))() |>
  as.data.frame() |>
  set_names(c("id", "p1", "p2"))

while(!"SHOVEL" %in% is_at$id) {
  is_at = rbind(
    is_at, 
    inner_join(from, is_at, by = c(from="id")) |>
      mutate(x = x+dx, y = y+dy) |>
      select(id, x, y)
  )

  from = filter(from, !(id %in% is_at$id & from %in% is_at$id))

  is_at = rbind(
    is_at, 
    inner_join(from, is_at, by = c(id="id")) |>
      mutate(x = x-dx, y = y-dy) |>
      select(id=from, x, y)
  )

  from = filter(from, !(id %in% is_at$id & from %in% is_at$id))

  drop = c()
  for (k in seq_len(nrow(between))) {
    p1 = between$p1[k] 
    p2 = between$p2[k]
    id = between$id[k]

    if (all(c(p1,p2) %in% is_at$id)) {
        is_at = rbind(
          is_at, 
          is_at |> 
            filter(id %in% c(p1,p2)) |>
            summarize(id = .env$id, x = mean(x), y = mean(y))
        )
      
      drop = c(drop, k)
    } else if (all(c(p1,id) %in% is_at$id)) {
      i = which(is_at$id == id)
      j = which(is_at$id == p1)

      x = 2*is_at$x[i] - is_at$x[j]
      y = 2*is_at$y[i] - is_at$y[j]

      is_at = rbind(
        is_at, 
        data.frame(id = p2, x = x, y = y)
      )
      drop = c(drop, k)
    } else if (all(c(p2,id) %in% is_at$id)) {
      i = which(is_at$id == id)
      j = which(is_at$id == p2)

      x = 2*is_at$x[i] - is_at$x[j]
      y = 2*is_at$y[i] - is_at$y[j]

      is_at = rbind(
        is_at, 
        data.frame(id = p1, x = x, y = y)
      )
      drop = c(drop, k)
    }
  }
  if (length(drop) != 0)
    between = between[-drop,]

  cat(nrow(is_at), nrow(from), nrow(between), "\n")
}

is_at |>
  filter(id == "SHOVEL")

## Task 2


#d = read_lines("day07/test.txt") |> 
d = read_lines("day07/input.txt") |> 
  unlist()

is_at = d |> str_subset("is at") |>
  str_split(" is at |,") |>
  (\(x) do.call(rbind, x))() |>
  as.data.frame() |>
  set_names(c("id", "x", "y")) |>
  mutate(
    x = as.numeric(x), y = as.numeric(y)
  )

from = d |> str_subset("from") |>
  str_split(" is |,| from ") |>
  (\(x) do.call(rbind, x))() |>
  as.data.frame() |>
  set_names(c("id", "dx", "dy", "from")) |>
  mutate(dx = as.numeric(dx), dy = as.numeric(dy))

between = d |> str_subset("between") |>
  str_split(" is between | and ") |>
  (\(x) do.call(rbind, x))() |>
  as.data.frame() |>
  set_names(c("id", "p1", "p2"))

ids = c(is_at$id, from$id, from$from, between |> unlist()) |> unique()

n = nrow(is_at) + nrow(from) + nrow(between)
m = length(ids)

# A x = b_x -> x = A^-1 b_x
# A y = b_y -> y = A^-1 b_y

A = matrix(0, nrow=n, ncol=m)
b_x = rep(NA, n) 
b_y = rep(NA, n)
j = 1

pwalk(
  is_at,
  function(id, x, y) {
    i = which(id == ids)
    
    A[j,i] <<- 1 
    b_x[j] <<- x
    b_y[j] <<- y
    
    j <<- j + 1
  }
)


pwalk(
  from,
  function(id, dx, dy, from) {
    i1 = which(id == ids)
    i2 = which(from == ids)

    A[j,i1] <<- 1 
    A[j,i2] <<- -1 

    b_x[j] <<- dx
    b_y[j] <<- dy
    
    j <<- j + 1
  }
)


pwalk(
  between,
  function(id, p1, p2) {
    i1 = which(id == ids)
    i2 = which(p1 == ids)
    i3 = which(p2 == ids)
    
    A[j,i1] <<- 2 
    A[j,i2] <<- -1 
    A[j,i3] <<- -1 
    
    b_x[j] <<- 0
    b_y[j] <<- 0
    
    j <<- j + 1
  }
)

Ainv = pracma::pinv(A)

x_pred = Ainv %*% b_x |> round(1) |> c() |> set_names(ids)
y_pred = Ainv %*% b_y |> round(1) |> c() |> set_names(ids)

cat(x_pred["X"],",", y_pred["X"],"\n",sep="")

