library(dplyr)

input <-
    readLines("2025/data/day8.txt") %>%       # character vector of length n
    strsplit(",") %>%                  # list of length n; each element is a character vector of length 3
    lapply(as.numeric) %>%
    do.call(rbind, .)           # integer matrix, n × 3

n <- nrow(input)

# lookup to covert from 1d to 2d index in lower diag matrix
lookup <- which(lower.tri(diag(n)), arr.ind = TRUE)

# compute distance and get N closest pairs
D <- dist(input)
connections_1d <- order(D)

# Part 1: connect 10000 closest pairs
groups <- 1:n
for (con_1d in connections_1d[1:1000]) {
    pair = lookup[con_1d,]
    new_val <- min(groups[pair])
    old_val <- max(groups[pair])
    groups[which(groups==old_val)] <- min(groups[pair])
}
prod(sort(table(groups), decreasing = TRUE)[1:3])


# Part 2: connect all boxes in a greedy way
groups <- 1:n
nb_groups <- n
for (con_1d in connections_1d) {
    pair = lookup[con_1d,]
    new_val <- min(groups[pair])
    old_val <- max(groups[pair])
    if (new_val != old_val) {
        nb_groups <- nb_groups - 1
        groups[which(groups==old_val)] <- min(groups[pair])
    }
    if (nb_groups == 1) {
        break
    }
}
prod(input[pair,1])
