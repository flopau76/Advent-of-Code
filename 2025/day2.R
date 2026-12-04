library(dplyr)

ranges <-
    readLines("2025/data/day2.txt", n=1) %>%
    strsplit(",") %>%
    .[[1]] %>%
    strsplit("-") %>%
    lapply(as.numeric) %>%
    do.call(rbind, .)

# Invalid IDs: patterns of length k repeated n times
# They are of shape a * (1 + 10^k + 10^2k + ... + 10^(n-1)k)

# Part 1
sum_repeated <- function(lo, hi, k, n) {
    # k: length of the pattern
    # n: nb of repetition
    mult  <- sum(10^(k * (0:(n - 1))))
    h_min <- pmax(10^(k - 1), ceiling(lo / mult))
    h_max <- pmin(10^k - 1,   floor(hi / mult))
    sum(mult * pmax(h_max - h_min + 1, 0) * (h_min + h_max) / 2)
}

sum_invalid <- function(lo, hi){
    total <- 0
    for (k in 1:5)
        total <- total + sum_repeated(lo, hi, k, 2)
    total
}

sum_invalid(ranges[, 1], ranges[, 2])

# Part 2
# patterns 
mobius <- c(1, -1, -1, 0, -1, 1, -1, 0, 0, 1)   # μ(1) .. μ(10)

sum_invalid_complex <- function(lo, hi) {
    total <- 0
    for (L in 2:10)                                   # total number of digits
        for (k in seq_len(L - 1))
            if (L %% k == 0)                          # pattern length divides L
                total <- total - mobius[L / k] * sum_repeated(lo, hi, k, L / k)
    total
}

sum_invalid_complex(ranges[, 1], ranges[, 2])
