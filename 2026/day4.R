library(dplyr)

input <- 
    readLines("2026/data/day4.txt") %>%
    strsplit("")

analyse_str <- function(chars) {
    # get the position of each different character
    char_pos <- split(seq_along(chars), chars)
    char_pos["?"] <- NULL
    if (length(char_pos) == 0)
        return(1)
    # check if size is enough to enencoding the chain
    for (size in  seq_along(chars)) {
        char_pos_print <- lapply(char_pos, \(p) unique(p %% size))
        # different char should not land on the same position
        if (anyDuplicated(unlist(char_pos_print)) == 0) {
            return(size)
        }
    }
}

# improved (vectorised) version
# uses a trick with euclidean division 
# to stores pairs (residual, encoding) as an integer
analyse_str_claude <- function(chars) {
    known <- chars != "?"
    if (!any(known)) return(1)
    # index of known characters (length n)
    pos  <- which(known) - 1L
    # encoding of known characters (length n)
    encoding <- match(chars[known], unique(chars[known]))
    # number of distinct characters + 1
    K    <- max(encoding) + 1L
    for (size in seq(max(encoding), length(chars))) {
        # keep unique pairs (residue, encoding)
        key <- unique((pos %% size) * K + encoding)
        # no residue used by 2 chars
        if (anyDuplicated(key %/% K) == 0) return(size)
    }
}

# Part 1
sum(sapply(input, analyse_str))
sum(sapply(input, analyse_str_claude))

# Part 2
analyse_str_claude(unlist(input))
