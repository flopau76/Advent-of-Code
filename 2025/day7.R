library(dplyr)

input <-
    readLines("2025/data/day7.txt") %>%       # character vector of length n
    strsplit("") %>%                  # list of length n; each element is a character vector of m single characters
    do.call(rbind, .)           # character matrix, n × m

class(input)

# position of splitters
splitters <- input == "^"

# position of input beam
prev_beam <- input[1,]=="S"

nr <- nrow(splitters)
nc <- ncol(splitters)

# Part 1: nb of splits
nb_split <- 0
for (i in seq_len(nr-1)+1) {
    unimpeded <- prev_beam & (!splitters[i,])
    impeded <- prev_beam & splitters[i,]
    split <- vector("logical", nc)
    split[2:nc] <- split[2:nc] | impeded[1:(nc-1)]
    split[1:(nc-1)] <- split[1:(nc-1)] | impeded[2:nc]
    nb_split <- nb_split + sum(impeded)
    prev_beam <- unimpeded | split
}

# Part 2: nb of timelines
# keeps tracks of the number of paths leading to a position
prev_beam <- as.numeric(input[1,]=="S")
for (i in seq_len(nr-1)+1) {
    unimpeded <- prev_beam * (1L-splitters[i,])
    impeded <- prev_beam * splitters[i,]
    split <- vector("numeric", nc)
    split[2:nc] <- impeded[1:(nc-1)]
    split[1:(nc-1)] <- split[1:(nc-1)] + impeded[2:nc]
    prev_beam <- unimpeded + split
}
format(sum(prev_beam), scientific=FALSE)
