library(UpSetR)

queries <- list(
  list(query.name = "Group", color = "red"),
  list(query.name = "Group", color = "red"),
  list(query.name = "Group", color = "blue"),
  list(query.name = "Other", color = "red"),
  list(),
  list()
)
legend <- UpSetR:::GuideGenerator(queries, c("black", "white"))
stopifnot(
  identical(as.character(legend$numbers), c("Group", "Group", "Other", "Query5", "Query6")),
  identical(as.character(legend$colors), c("red", "blue", "red", "black", "white"))
)
