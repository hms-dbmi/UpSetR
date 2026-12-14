library(UpSetR)
grDevices::pdf(NULL)

text_labels <- function(grob) {
  if (inherits(grob, "text")) return(grob$label)
  unlist(lapply(c(grob$grobs, as.list(grob$children)), text_labels), use.names = FALSE)
}

intersection_breaks <- function(peak, scale = "identity") {
  data <- fromExpression(c(A = peak, B = 2, "A&B" = 1))
  plot <- suppressWarnings(upset(data, sets = c("A", "B"), show.numbers = "no",
                                 scale.intersections = scale))
  axis <- plot$Main_bar$grobs[[which(plot$Main_bar$layout$name == "axis-l")]]
  as.numeric(text_labels(axis))
}

for (peak in c(2, 8, 11)) {
  breaks <- intersection_breaks(peak)
  stopifnot(length(breaks) > 1L, 0 %in% breaks, all(breaks == trunc(breaks)),
            length(unique(diff(breaks))) == 1L)
}

log_breaks <- intersection_breaks(2, "log2")
stopifnot(any(log_breaks != trunc(log_breaks)))
invisible(grDevices::dev.off())
