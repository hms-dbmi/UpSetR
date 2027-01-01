library(UpSetR)

# Repeated memberships must be counted exactly, including zero-count sets.
expected <- data.frame(A = c(1, 1, 1), B = c(0, 0, 1), C = c(0, 0, 0))
counts <- c(A = 2, "A&B" = 1, C = 0)
stopifnot(identical(fromExpression(counts), expected))

# Factor codes depend on the order of the levels, not the counts.
labels <- factor(c("2", "1", "0"), levels = c("2", "0", "1"))
names(labels) <- names(counts)
stopifnot(identical(fromExpression(labels), expected))

for (bad in c(0.5, 1.9, -1, NA_real_, Inf)) {
  result <- tryCatch(fromExpression(c(A = 1, B = bad)), error = identity)
  stopifnot(inherits(result, "error"),
            grepl("non-negative whole numbers", conditionMessage(result)))
}
