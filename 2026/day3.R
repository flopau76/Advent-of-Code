library(dplyr)

grid <-
    readLines("2026/data/day3.txt") %>%       # character vector of length n
    strsplit("") %>%                  # list of length n; each element is a character vector of m single characters
    do.call(rbind, .) %>%       # character matrix, n × m
    {. == "#"}

n <- nrow(grid) # 141
m <- ncol(grid) # 141

## Part 1: count squares
# iterate over top left corner positions
nb_squares <- 0
for (i in 1:(n-1)) {
    for (j in 1:(m-1)) {
        # iterate over square size
        for (s in 1:min(n-i, m-j)) {
            nb_squares <- nb_squares + (grid[i, j] &&
                                        grid[i, j+s] &&
                                        grid[i+s, j] &&
                                        grid[i+s, j+s])
        }
    }
}

# more efficient iteration
nb_squares <- 0
for (s in seq_len(min(n, m) - 1)) {
    r <- seq_len(n-s)
    c <- seq_len(m-s)
    nb_squares <- nb_squares + sum(grid[r,c] & grid[r+s,c] &
                                    grid[r,c+s] & grid[r+s,c+s])
}

## Part 2: include rotated squares
nb_squares <- 0
for (a in seq_len(n-1)) {
    for (b in 0:(n-1-a)) {
        r <- seq_len(n-a-b) + b
        c <- seq_len(m-a-b)
        nb_squares <- nb_squares + sum(grid[r,c] & grid[r+a,c+b] &
                                        grid[r-b,c+a] & grid[r+a-b,c+a+b],
                                        na.rm=TRUE)
    }
}