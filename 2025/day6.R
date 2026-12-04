library(dplyr)

# Part 1
input <-
    readLines("2025/data/day6.txt") %>%
    trimws() %>%
    strsplit(" +")      # regex matching multiple space
values <-
    input[1:(length(input)-1)] %>%
    lapply(as.numeric) %>%
    do.call(rbind, .)
operators <- input[[length(input)]]

sums  <- apply(values, 2, sum)
prods <- apply(values, 2, prod)
results <- ifelse(operators == "+", sums, prods)
format(sum(results), scientific=FALSE)

# Part 2: different input convention
lines <- readLines("2025/data/day6.txt")

# pad every line to the same width so the columns line up
lines <- formatC(lines, width = max(nchar(lines)), flag = "-")

grid <- do.call(rbind, strsplit(lines[-length(lines)], ""))   # digit rows only
nums <- as.numeric(apply(grid, 2, paste, collapse = ""))      # one number per column

blank <- is.na(nums)                  # all-space columns separate the problems
group <- cumsum(blank)[!blank]        # problem number for each remaining column
nums  <- nums[!blank]

ops <- strsplit(trimws(lines[length(lines)]), " +")[[1]]
format(sum(ifelse(ops == "+", tapply(nums, group, sum), tapply(nums, group, prod))), scientific=FALSE)
