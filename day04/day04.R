library(tidyverse)

colors = str_split(c("roygbv"), "")[[1]]

#d = read_lines("day04/test.txt") |> 
d = read_lines("day04/input.txt") |> 
  str_split("")

match = function(pat, full) {
  if (length(pat) == 0) return(FALSE)
  
  n = ceiling(length(full)/length(pat))
  rep_pat = rep(pat,n)[seq_along(full)]

  all( (full == rep_pat)[full != "?"] )
}

answers = c("rgb", "vr", "ovyvo", "bvbg", "b", "r") |> str_split("")

map2_lgl(answers, d, match)

find_match = function(full, pat = c()) {
  if (match(pat, full)) return(pat)
  
  if (length(pat) == length(full)) return(rep("*", length(full)+1))

  i = length(pat) + 1
  new = full[i]
  if (new == "?") {
    
    res = map(colors, \(x) find_match(full, c(pat, x)))

    #browser()
    return(res[[which.min(map_int(res, length))]])

  } else {
    return( find_match(full, c(pat, full[i])) )
  }
} 

map(d, find_match, .progress = TRUE) |> map_int(length) |> sum()
  

## Task 2

#d = read_lines("day04/test2.txt") |> 
d = read_lines("day04/input.txt") |> 
  str_split("") |>
  reduce(c)



match2 = function(full, i) {
  #full = d
  #i = 16
  pat = full[seq_len(i)]

  wild_ids = cumsum(duplicated(pat[pat == "?"])) |> as.character()
  pat[pat=="?"] = wild_ids

  n = ceiling(length(full)/length(pat))
  rep_pat = rep(pat,n)[seq_along(full)]

  # colors have to match colors
  cond1 = (full == rep_pat)[full %in% colors & rep_pat %in% colors]

  # repeated ? have to match only one color (or other ?)
  cond2 = map(wild_ids, \(x) full[rep_pat == x] |> unique() |> length() ) |>
    map_lgl(\(x) x %in% 1:2)

  all(cond1) & all(cond2)
}

i = 1
while(!match2(d,i)) {
  i = i+1
  print(i)
}



