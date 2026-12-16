library(UpSetR)

members <- data.frame(
  bike = c(TRUE, TRUE, TRUE, FALSE, FALSE),
  train = c(FALSE, TRUE, FALSE, TRUE, FALSE)
)
numeric_members <- as.data.frame(lapply(members, as.integer))
logical_plot <- suppressWarnings(upset(members))
numeric_plot <- suppressWarnings(upset(numeric_members))

stopifnot(
  inherits(logical_plot, "upset"),
  identical(logical_plot$Set_names, numeric_plot$Set_names),
  identical(logical_plot$New_data, members)
)

with_metadata <- cbind(selected = members$bike, note = letters[1:5], numeric_members)
metadata_plot <- suppressWarnings(upset(with_metadata))
stopifnot(
  identical(metadata_plot$Set_names, numeric_plot$Set_names),
  identical(metadata_plot$New_data, with_metadata)
)
