# Michał Błoch 114790

calculate_seats <- function(voting_results,
                            number_of_seats,
                            thresholds,
                            total = FALSE) {
  
  n_regions <- length(voting_results)
  
  region_results <- vector("list", n_regions)
  
  for (i in seq_len(n_regions)) {
    
    votes <- voting_results[[i]]
    seats_to_allocate <- number_of_seats[[i]]
    threshold <- thresholds[[i]]
    
    parties <- names(votes)
    total_votes <- sum(votes)
    
    eligible <- votes / total_votes >= threshold
    
    seats <- setNames(rep(0L, length(votes)), parties)
    
    if (any(eligible)) {
      current_votes <- votes
      current_votes[!eligible] <- 0
      
      for (s in seq_len(seats_to_allocate)) {
        max_value <- max(current_votes)
        winners <- names(current_votes)[current_votes == max_value]
        
        winner <- sample(winners, 1)
        
        seats[winner] <- seats[winner] + 1L
        
        current_votes[winner] <- votes[winner] / (seats[winner] + 1)
      }
    }
    
    region_results[[i]] <- seats
  }
  
  result_df <- as.data.frame(do.call(rbind, region_results))
  rownames(result_df) <- seq_len(n_regions)
  
  if (isTRUE(total)) {
    total_row <- as.data.frame(t(colSums(result_df)))
    rownames(total_row) <- 1
    return(total_row)
  }
  
  return(result_df)
}
