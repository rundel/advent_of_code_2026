library(tidyverse)

#d = read_lines("day03/test.txt") |> 
d = read_lines("day03/input.txt") |> 
  str_split("") |>
  (\(x) do.call(rbind,x))()

n = max(dim(d))

df = which(d == "#", arr.ind = TRUE)

count = 0
for (i in seq_len(nrow(df))) {
  r = df[i,1]
  c = df[i,2]
  if (max(r,c) == n)
    next

  for (j in seq(max(r,c)+1, n)-max(r,c)) {
    if (d[r+j,c  ] == "#" &&
        d[r  ,c+j] == "#" &&
        d[r+j,c+j] == "#") 
    {
      cat(r,c,j,"\n")
      count = count+1    
    }
  }
}

count


## Task 2

library(tidyverse)

#d = read_lines("day03/test2.txt") |> 
d = read_lines("day03/input.txt") |> 
  str_split("") |>
  (\(x) do.call(rbind,x))()

n = max(dim(d))

df1 = which(d == "#", arr.ind = TRUE) |>
  as.data.frame() |>
  arrange(col, row) |>
  as.matrix()

df2 = which(d == "#", arr.ind = TRUE) |>
  as.data.frame() |>
  arrange(row, col) |>
  as.matrix()

df = df2

m = dist(df) |> as.matrix()
m2 = dist(df) |> as.matrix()
m[upper.tri(m,diag = TRUE)] = NA
# 2 4 6 8

get_val = function(i,j) {
  m[i,j]
}

res = list()
n = 0
apply(m, 2, c, simplify = FALSE) |>
  unname() |>
  iwalk(
    function(x, i) {
      x = na.omit(x)
      j = i+1
      while (length(x) >= 3) {
        cur = x[1]
        x = x[-1]
        
        cond1 = near(cur, x)
        for (k in which(cond1)) {
          l = as.integer(names(cond1)[k])
          #browser()

          k = intersect(which(near(cur,  m[,j])), which(near(cur, m[,l])))
          if (length(k==1) && near(m[k,i], sqrt(2)*cur)) {
            n <<- n+1
            #res <<- c(res, list(c(i,j,l,k)))
          }
          #browser()
        }
        j = j + 1
      }

      #cat("\n\nn = ",n,"\n\nj = ", j,"\n")
    }
  )

n
#res
