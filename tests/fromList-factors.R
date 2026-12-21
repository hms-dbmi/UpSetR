library(UpSetR)

sets <- list(
  left = factor(c("red", "blue"), levels = c("red", "blue", "green")),
  right = c("blue", "green")
)
expected <- data.frame(left = c(1L, 1L, 0L), right = c(0L, 1L, 1L))
stopifnot(identical(fromList(sets), expected))

sets$right <- factor(sets$right, levels = c("green", "blue"))
stopifnot(identical(fromList(sets), expected))

sets <- list(left = factor(c("1", "4", NA)), right = c("1", "2", NA, "NA"))
stopifnot(identical(fromList(sets), fromList(lapply(sets, as.character))))
