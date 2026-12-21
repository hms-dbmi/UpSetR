#' List of named vectors to UpSetR converter
#' 
#' @description A function to convert a list of named vectors to a data frame compatible with UpSetR.
#' @param input A list of named vectors to be converted to a data frame compatible with UpSetR
#' @param na.rm If \code{TRUE}, omit missing values from the sets. By default, \code{NA}
#'   counts as a set element.
#' @note See "Basic Usage" vignette for an example on how to use this function in UpSetR.
#' @examples
#' fromList(list(up = c("gene-A", NA), down = c("gene-B", NA)), na.rm = TRUE)
#' @export 
fromList <- function(input, na.rm = FALSE){
  # Flatten factors by label when the list contains other vector types.
  element_vectors <- lapply(input, function(x) {
    if (is.factor(x)) as.character(x) else x
  })
  elements <- unique(unlist(element_vectors))
  if (na.rm) {
    elements <- elements[!is.na(elements)]
  }
  data <- unlist(lapply(input, function(x){x <- as.vector(match(elements, x))}))
  data[is.na(data)] <- as.integer(0); data[data != 0] <- as.integer(1)
  data <- data.frame(matrix(data, ncol = length(input), byrow = F))
  data <- data[which(rowSums(data) !=0), ]
  names(data) <- names(input)
  return(data)
}
