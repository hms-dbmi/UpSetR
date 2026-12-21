library(UpSetR)

sets <- list(up = c("gene-A", "gene-B", NA), down = c("gene-B", NA, "gene-C"))
with_missing <- data.frame(up = c(1L, 1L, 1L, 0L), down = c(0L, 1L, 1L, 1L))
without_missing <- data.frame(up = c(1L, 1L, 0L), down = c(0L, 1L, 1L))
stopifnot(
  identical(fromList(sets), with_missing),
  identical(fromList(sets, na.rm = TRUE), without_missing),
  identical(fromList(list(up = c(NA_character_, "NA"), down = "NA"), na.rm = TRUE),
            data.frame(up = 1L, down = 1L)),
  identical(fromList(list(up = NA_character_, down = NA_character_), na.rm = TRUE),
            data.frame(up = integer(), down = integer()))
)
