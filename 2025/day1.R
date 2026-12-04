library(dplyr)

test = c("L68", "L30", "R48", "L5", "R60", "L55", "L1", "L99", "R14", "L82")

START <- 50
moves <- 
    read.table("2025/data/day1.txt")$V1 %>%
    # test %>%
    chartr("RL", "+-", .) %>%
    as.integer() %>%
    c(START, .)        # adding start_position

## Part 1: number of times it ends on 0
values <- cumsum(moves)
positions <- values %% 100      # in 0, 99
turns <- values %/% 100         # nb of turns
sum(positions==0)

## Part 2: number of times it points at 0
# crossings: 50-110, 50-100-105         OK
# up and down: 239-300-261              COUNTED TWICE
# down and up: 50-0-2                   MISSING
# down to zero: 50-0-END                MISSING
crossings <- abs(diff(turns))

n <- length(moves)
up_down <- (positions[-c(1,n)]==0) & (moves[-c(1,n)]>0) & (moves[-c(1, 2)]<0)
down_up <- (positions[-c(1,n)]==0) & (moves[-c(1,n)]<0) & (moves[-c(1, 2)]>0)

sum(crossings) - sum(up_down) + sum(down_up) + (positions[n]==0 & values[n]<0)
