library(UpSetR)

members <- data.frame(A = c(1L, 1L, 0L, 0L), B = c(0L, 1L, 1L, 1L))
metadata <- list(
  data = data.frame(sets = c("A", "B"), Score = c(13, 25)),
  plots = list(list(type = "hist", column = "Score", assign = 20))
)

text_sizes <- function(grob) {
  if (inherits(grob, "text")) {
    return(grob$gp$fontsize)
  }
  unlist(lapply(c(grob$grobs, as.list(grob$children)), text_sizes))
}

axis_sizes <- function(...) {
  plot <- upset(members, set.metadata = metadata, ...)
  histogram <- plot$set.metadata.plots[[1L]]
  axis <- histogram$grobs[match(c("xlab-b", "axis-b"), histogram$layout$name)]
  unname(vapply(axis, function(grob) unique(text_sizes(grob)), numeric(1)))
}

grDevices::pdf(NULL)
stopifnot(
  isTRUE(all.equal(axis_sizes(), c(8.3, 7))),
  isTRUE(all.equal(axis_sizes(text.scale = 2), c(16.6, 14))),
  isTRUE(all.equal(axis_sizes(text.scale = c(1, 1, 3, 4, 1, 1)), c(8.3, 7)))
)
invisible(grDevices::dev.off())
