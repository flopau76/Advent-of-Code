library(dplyr)

input <-
    readLines("2025/data/day7.txt") %>%       # character vector of length n
    strsplit("") %>%                  # list of length n; each element is a character vector of m single characters
    do.call(rbind, .)           # character matrix, n × m

class(input)

# position of beam entry
beam <- which(input[1,]=="S")
