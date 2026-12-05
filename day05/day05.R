library(tidyverse)

#d = read_lines("day05/test.txt") |> 
d = read_lines("day05/input.txt") |> 
  str_split(" ") |>
  unlist()


process = function(input, cur=0) {
  for(x in input) {
    old = cur

    if (str_detect(x, "\\[\\d\\]")) {
      d = x |> str_remove_all("\\[|\\]") |> as.numeric()
      if (cur == 0)
        cur = d
      else
        cur = cur*10 + d
    } else if (str_detect(x,"\\[\\*\\d\\]")) {
      d = x |> str_remove_all("\\[|\\]|\\*") |> as.numeric()
      cur = cur * d
    } else if (str_detect(x,"\\[/\\d\\]")) {
      d = x |> str_remove_all("\\[|\\]|/") |> as.numeric()
      cur = floor(cur / d)
    } else if (str_detect(x,"\\[\\d\\->\\d\\]")) {
      d = x |> str_remove_all("\\[|\\]") |> str_split("\\->") |> unlist()
      cur = as.character(cur) |> str_replace_all(d[1],d[2]) |> as.integer()
    } else if (str_detect(x,"\\[oct\\]")) {
      cur = as.octmode(cur) |> as.character() |> as.integer()
    } else if (str_detect(x,"\\[bksp\\]")) {
      cur = floor(cur/10)
    }

    if (cur > 9999)
      cur = old
  }
  return(cur)
}

stopifnot(process("[3]", 0) == 3)
stopifnot(process("[3]", 1) == 13)

stopifnot(process(c("[3]","[1]","[0]"), 0) == 310)

stopifnot(process("[*3]", 1) == 3)

stopifnot(process("[/7]", 118) == 16)
stopifnot(process("[1->8]", 101) == 808)

stopifnot(process("[oct]", 123) == 173)
stopifnot(process("[oct]", 173) == 255)

stopifnot(process("[bksp]", 0) == 0)
stopifnot(process("[bksp]", 26) == 2)

stopifnot(process("[*2]", 8192) == 8192)




#keys = c(
#  paste0("[",0:9,"]"),
#  paste0("[*",0:9,"]"),
#  paste0("[/",0:9,"]"),
#  expand.grid(0:9,0:9) |>
#    glue::glue_data("[{Var1}->{Var2}]"),
#  "[oct]",
#  "[bksp]"
#)

# Task 1

z = expand_grid(
  k1 = d, k2 = d, k3 = d
) |>
  rowwise() |>
  transmute(
    x = list(c(k1,k2,k3)),
    n = process(c(k1,k2,k3))
  ) 

z$n |> unique() |> sum()


# Task 2

keys = d
states = 0

prev_size = 0

while (length(states) > prev_size) {
  prev_size = length(states)
  step = expand_grid(
    key = d,
    state = states
  ) |>
    rowwise() |>
    transmute(
      new = process(key, state)
    )

  states = step$new |> unique()
  print(length(states))
}

sum(states)