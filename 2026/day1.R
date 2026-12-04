data <- read.table("2026/data/day1.txt", col.names="ID")$ID

# Get the 3 most frequent vaules
## Option 1: tabulate
u <- unique(data)
counts <- tabulate(match(data, u))
prod(u[order(counts, decreasing = FALSE)[1:3]])

## Option 2: table (calls unique and tabulate under the hood)
prod(as.integer(names(sort(table(data), decreasing=TRUE)[1:3])))

