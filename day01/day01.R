library(tidyverse)

x = read_lines("input.txt") |> as.integer()
table(x) |> sort(decreasing = TRUE) |> names() |> as.integer() |> (\(x) x[1:3])() |> prod()


table(x) |> sort(decreasing = FALSE) |> names() |> as.integer() |> (\(x) x[1:3])() |> prod()
