# Michał Błoch 114790

flatten <- function(a) {
  result <- list()
  
  for (nm in names(a)) {
    elem <- a[[nm]]
    
    if (is.list(elem) && !is.object(elem)) {
      result <- c(result, flatten(elem))
    } else {
      result[[nm]] <- elem
    }
  }
  
  result
}
