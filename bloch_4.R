# Michał Błoch 114790

findSequence <- function(
    s,
    patt = ".*",
    otherConditions = function(x) TRUE
) {
  sequences <- unlist(strsplit(s, "_+"))
  
  sequences <- sequences[sequences != ""]
  
  if (length(sequences) == 0) {
    warning("There are no sequences in a passed string.")
    return(invisible(NULL))
  }
  
  idx_patt <- grepl(patt, sequences)
  
  idx_other <- vapply(sequences, otherConditions, logical(1))
  
  result <- sequences[idx_patt & idx_other]
  
  if (length(result) == 0) {
    warning("There are no sequences satisfying given conditions.")
    return(invisible(NULL))
  }
  
  return(result)
}

