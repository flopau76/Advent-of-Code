library(dplyr)

input <-
    readLines("2025/data/day3.txt") %>%
    strsplit("") %>%
    lapply(as.integer) %>%
    do.call(rbind, .)

n <- nrow(input)
m <- ncol(input)

first = apply(input[,-ncol(input)], 1, which.max)
second = apply(input * (col(input) > first), 1, max)

rows <- seq_len(nrow(input))
sum(10 * input[cbind(rows, first)] + second)

get_value <- function(input, k) {
    # k: nb of digits required
    n <- ncol(input)
    mask <- col(input)
    rows <- seq_len(nrow(input))
    prev_id <- integer(nrow(input))
    value <- 0
    for (i in 1:k) {
        mult <- 10^(k-i)
        current_mask <- (mask > prev_id) & (mask<=n-k+i)
        current_id = apply(input * current_mask, 1, which.max)
        value <- value + sum(mult * input[cbind(rows, current_id)])
        prev_id <- current_id
    }
    return(value)
}

format(get_value(input, 12), scientific=FALSE)
