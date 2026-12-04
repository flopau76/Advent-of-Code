library(dplyr)

getwd()

### Part 1
# Create color mapper
colors <- strsplit("oygbvr", "")[[1]]
colors_dict <- setNames(seq_along(colors), colors)

# Load instructions
positions <-
# "roygbvroygbvroygbv" %>%
readLines("2026/data/day2.txt", n=1) %>%
    paste0("r", .) %>%      # add starting position
    strsplit("") %>%
    .[[1]] %>%
    colors_dict[.] %>%
    unname()

# Compute distance between two adjacent positions
walk <- (diff(positions) -1) %% length(colors) + 1
sum(walk)

### Part 2
# Option 1: use some maths
# Note: the starting position ('r') must be the last color in `colors`
counts <- table(positions)
length(colors) * (sum(counts)-length(counts)) + # distance within each color
    sum(length(colors)-diff(as.integer(names(counts)))) # distance from one color to the previous one

# Option 2: reordering + bruteforce
# (Not done)
