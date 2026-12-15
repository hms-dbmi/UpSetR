library(UpSetR)

panel_bounds <- function(layout, column) {
  columns <- vapply(layout$children, function(child) {
    min(child$parent$layout.pos.col)
  }, numeric(1L))
  branches <- layout$children[columns == column]
  row_spans <- vapply(branches, function(child) {
    diff(range(child$parent$layout.pos.row))
  }, numeric(1L))
  branch <- branches[[which.max(row_spans)]]
  arrange <- branch$children[[1L]]
  row <- arrange$parent$layout$nrow
  cell <- arrange$children[[sprintf("arrange.%d-1-%d-1", row, row)]]
  plot <- cell$children[[1L]]
  panel <- grep("^panel\\.", names(plot$children), value = TRUE)

  grid::upViewport(0L)
  grid::downViewport(grid::vpPath(layout$parent$name, branch$parent$name,
                                 arrange$parent$name, cell$parent$name,
                                 plot$parent$name, panel))
  vapply(0:1, function(y) {
    grid::deviceLoc(grid::unit(0, "npc"), grid::unit(y, "npc"),
                    valueOnly = TRUE)$y
  }, numeric(1L))
}

check_alignment <- function(ratio, metadata_columns = 0L, ...) {
  sets <- fromList(list(A = 1:4, B = 3:7, C = 4:10))
  sets$score <- seq_len(nrow(sets))
  plot <- suppressWarnings(grid::grid.grabExpr(print(upset(
    sets, nsets = 3L, mb.ratio = ratio, ...
  ))))

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  grid::grid.draw(plot)
  layout <- plot$childrenvp[[1L]]
  matrix <- panel_bounds(layout, column = metadata_columns + 21L)
  sizes <- panel_bounds(layout, column = metadata_columns + 1L)
  stopifnot(isTRUE(all.equal(matrix, sizes)))
  if (metadata_columns > 0L) {
    metadata <- panel_bounds(layout, column = 1L)
    stopifnot(isTRUE(all.equal(matrix, metadata)))
  }
}

for (share in c(0.30, 0.301, 0.57, 0.573, 0.575, 0.699, 0.70)) {
  check_alignment(c(share, 1 - share))
}

check_alignment(c(0.575, 0.425), metadata_columns = 20L,
                set.metadata = list(
                  data = data.frame(sets = c("A", "B", "C"), value = 1:3),
                  plots = list(list(type = "hist", column = "value",
                                    assign = 20))
                ))
check_alignment(c(0.573, 0.427), boxplot.summary = "score", att.pos = "top")
check_alignment(c(0.575, 0.425), query.legend = "top",
                queries = list(list(query = intersects, params = list("A"),
                                    active = TRUE)),
                attribute.plots = list(
                  gridrows = 45, ncols = 1,
                  plots = list(list(plot = histogram, x = "score",
                                    queries = FALSE))
                ))
