# Michał Błoch 114790

find_path <- function(maze, point_start, point_end) {
  
  get_neighbors <- function(point) {
    neighbors <- list()
    for (edge in maze) {
      if (identical(edge$from, point)) {
        neighbors <- append(neighbors, list(edge$to))
      }
      if (identical(edge$to, point)) {
        neighbors <- append(neighbors, list(edge$from))
      }
    }
    return(neighbors)
  }
  
  path <- list()
  visited <- list()
  
  dfs <- function(current_point, path) {
    path <- append(path, list(current_point))
    
    if (identical(current_point, point_end)) {
      return(path)
    }
    
    visited <<- append(visited, list(current_point))
    
    neighbors <- get_neighbors(current_point)
    
    for (neighbor in neighbors) {
      if (!any(sapply(visited, function(x) identical(x, neighbor)))) {
        result <- dfs(neighbor, path)
        if (!is.null(result)) {
          return(result)
        }
      }
    }
    
    return(NULL)
  }
  
  return(dfs(point_start, path))
}