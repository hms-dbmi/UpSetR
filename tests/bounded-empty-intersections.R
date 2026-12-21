library(UpSetR)

# Include observed rows first, then empty rows in their original grid order.
sets <- data.frame(
  A = c(0L, 1L, 1L, 0L),
  B = c(0L, 0L, 0L, 1L),
  C = c(0L, 0L, 0L, 0L)
)
counts <- UpSetR:::Counter(sets, 3L, 1L, names(sets), 4L, "gray23",
                          "freq", "degree", NULL, "on", TRUE)
expected <- data.frame(
  A = c(1, 0, 1, 0),
  B = c(0, 1, 1, 0),
  C = c(0, 0, 0, 1),
  freq = c(2, 1, 0, 0),
  x = seq_len(4L),
  color = rep("gray23", 4L),
  stringsAsFactors = FALSE
)
rownames(expected) <- c(3L, 2L, 7L, 8L)
stopifnot(identical(counts, expected))

# The reported configuration only displays 40 of the 2^23 combinations.
sets <- as.data.frame(rbind(diag(23L), diag(23L)))
pdf(NULL)
plot <- upset(sets, nsets = 23L, order.by = "freq", empty.intersections = "on")
stopifnot(inherits(plot, "upset"))
invisible(dev.off())
