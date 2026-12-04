library(dplyr)

input <-
    readLines("2025/data/day4.txt") %>%
    strsplit("") %>%
    do.call(rbind, .) %>%
    {.=="@"}

# Part 1
remove_rolls <- function(input) {
    n <- nrow(input)
    m <- ncol(input)

    padded <- matrix(FALSE, n + 2, m + 2)
    padded[2:(n + 1), 2:(m + 1)] <- input

    id_r <- 2:(n+1)
    id_c <- 2:(m+1)

    neighbors <- 0
    for (dr in -1:1) {
        for (dc in -1:1) {
            if (dr != 0 || dc != 0) {
                neighbors <- neighbors + padded[id_r + dr, id_c + dc]
            }
        }
    }
    return((neighbors<4)*input)
}

sum(remove_rolls(input))


# Part 2
remove_rolls_recu <- function(input) {
    nb_moved_tot <- 0
    nb_moved_prev <- 1
    while (nb_moved_prev>0) {
        moveable <- remove_rolls(input)
        input <- input * (1-moveable)
        nb_moved_prev <- sum(moveable)
        nb_moved_tot <- nb_moved_tot + nb_moved_prev
    }
    return(nb_moved_tot)
}
remove_rolls_recu(input)
