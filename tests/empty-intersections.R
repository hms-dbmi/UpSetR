library(UpSetR)
grDevices::pdf(NULL)

input <- data.frame(A = c(1, 1, 0), B = c(0, 0, 1), C = c(0, 0, 1))

bar_counts <- function(empty, limit) {
  plot <- suppressMessages(suppressWarnings(upset(
    input, sets = names(input), keep.order = TRUE, nintersects = limit,
    empty.intersections = empty
  )))
  main_bar <- plot$Main_bar
  panel <- main_bar$grobs[[match("panel", main_bar$layout$name)]]
  labels <- Filter(function(grob) inherits(grob, "text"), panel$children)
  stopifnot(length(labels) == 1L)
  as.integer(labels[[1L]]$label)
}

for (limit in c(2L, NA_integer_)) {
  expected <- bar_counts(NULL, limit)
  stopifnot(
    identical(expected, c(2L, 1L)),
    identical(bar_counts("off", limit), expected),
    any(bar_counts("on", limit) == 0L)
  )
}

invisible(grDevices::dev.off())
