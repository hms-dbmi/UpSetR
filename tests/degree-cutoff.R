library(UpSetR)

grDevices::pdf(NULL)

counts <- c(A = 9, B = 8, C = 7, "A&B" = 6, "A&C" = 5, "B&C" = 4, "A&B&C" = 3)
sets <- c("A", "B", "C")
input <- fromExpression(counts)

bar_counts <- function(...) {
  plot <- suppressWarnings(upset(input, sets = sets, keep.order = TRUE,
                                 order.by = "freq", ...))
  bars <- plot$Main_bar
  panel <- bars$grobs[[match("panel", bars$layout$name)]]
  as.integer(unlist(lapply(panel$children, function(child) child$label),
                    use.names = FALSE))
}

stopifnot(
  identical(bar_counts(group.by = "degree", nintersects = NA), as.integer(counts)),
  identical(bar_counts(group.by = "degree", cutoff = 1, nintersects = NA), c(9L, 6L, 3L)),
  identical(bar_counts(group.by = "degree", cutoff = 2, nintersects = NA), c(9L, 8L, 6L, 5L, 3L)),
  identical(bar_counts(group.by = "degree", cutoff = 1, nintersects = 2), c(9L, 6L)),
  identical(bar_counts(group.by = "degree", cutoff = 1, nintersects = NA,
                       decreasing = FALSE), c(3L, 4L, 7L)),
  identical(bar_counts(group.by = "degree", cutoff = 1,
                       intersections = strsplit(names(counts), "&", fixed = TRUE)), c(9L, 6L, 3L)),
  identical(bar_counts(group.by = "sets", cutoff = 1, nintersects = NA), c(9L, 8L, 7L))
)

invalid_cutoff <- try(bar_counts(group.by = "degree", cutoff = 0), silent = TRUE)
stopifnot(inherits(invalid_cutoff, "try-error"),
          grepl("positive whole number", conditionMessage(attr(invalid_cutoff, "condition")), fixed = TRUE))

grDevices::dev.off()
