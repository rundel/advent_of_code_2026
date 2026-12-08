library(tidyverse)

#d = read_file("day08/test.txt") |>
d = read_file("day08/input.txt") |> 
  str_remove_all("Seed: |Password start: |Password length: ") |>
  str_split("\n") |>
  unlist()

x = d[1] |> str_split("") |> unlist()
pstart = d[2] |> as.numeric()
pend = d[3] |> as.numeric()

i = 1
l = 0

repeat {
  x = c(x, rev(x[i:(i+l)]))
  i = i+1
  l = l+1

  #print(length(x))
  if (length(x) > pstart+pend)
    break
}

x[pstart:(pstart+pend-1)] |> paste(collapse="")

## Task 2

#      123456789012345
#      abcdeacbedccaed
#    i -----1325437654
# step -----122333

# Step n:
#x[n:(2*n-1)]
#len = 5 + n*(n+1)/2

#d = read_file("day08/test.txt") |>
d = read_file("day08/input.txt") |> 
  str_remove_all("Seed: |Password start: |Password length: ") |>
  str_split("\n") |>
  unlist()

x = d[1] |> str_split("") |> unlist()
pstart = d[2] |> as.numeric() + 100000000000000
pend = d[3] |> as.numeric()

n = length(x)

map(
  pstart:(pstart + pend - 1),
  \(l) {
    repeat {
      k = polyroot(c(-2*(l-n),1,1)) |> Re() |> ceiling() |> discard(\(x) x<0)

      j = k*(k+1)/2 + n
      i = j - k + 1

      l = rev(k:(2*k-1))[which(l == i:j)]

      if (l <= length(x)) {
        break
      }
    }
    x[l]
  }
) |>
  paste(collapse="")


