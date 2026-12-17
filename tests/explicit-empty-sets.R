library(UpSetR)

members <- data.frame(
  offset = 0L,
  leading = 0L,
  bike = c(1L, 0L, 1L, 0L, 1L, 0L),
  train = c(1L, 1L, 0L, 0L, 0L, 0L),
  trailing = 0L,
  note = letters[1:6]
)
sets <- c("trailing", "train", "leading", "bike")
plot <- suppressWarnings(upset(members, sets = sets, keep.order = TRUE,
                               set_size.show = TRUE))
panel <- plot$Sizes$grobs[[which(plot$Sizes$layout$name == "panel")]]
labels <- Filter(function(grob) inherits(grob, "text"), panel$children)
stopifnot(
  identical(plot$Set_names, sets),
  identical(plot$New_data, members),
  length(labels) == 1L,
  identical(as.numeric(labels[[1L]]$label), c(0, 2, 0, 3))
)

intersections <- list("leading", "train", "trailing")
plot <- suppressWarnings(upset(members, intersections = intersections,
                               keep.order = TRUE))
stopifnot(identical(plot$Set_names, unlist(intersections)))
