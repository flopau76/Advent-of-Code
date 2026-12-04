library(dplyr)

input <- readLines("2025/data/day5.txt")

n <- match("", input)
ranges <-
    input[1:(n-1)] %>%
    strsplit("-") %>%
    lapply(as.numeric) %>%
    do.call(rbind, .)

values <-
    input[(n+1):length(input)] %>%
    as.numeric()

# step 1: sort and simplify overlapping ranges
## sort ranges
ranges <- ranges[order(ranges[, 1], ranges[, 2]),]
## merge overlapping ones
group <- cumsum(c(TRUE, ranges[-1, 1] > cummax(ranges[-nrow(ranges), 2])))
merged <- cbind(tapply(ranges[, 1], group, min),
                tapply(ranges[, 2], group, max))

# Part 1: elements in range
in_range <- function(values, sorted_ranges) {
    id <- findInterval(values, sorted_ranges[, 1])   # 0 if below the first start
    id > 0 & values <= sorted_ranges[pmax(id, 1), 2]
}

sum(in_range(values, merged))

# Part 2
format(sum(merged[,2]-merged[,1]+1), scientific=FALSE)
