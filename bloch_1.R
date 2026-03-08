# Michał Błoch 114790

plot_maze <- function(maze, width_path, width_wall, col_path="white", col_wall="black") {
  
  all_points <- do.call(rbind, lapply(maze, function(x) rbind(x$from, x$to)))
  max_row <- max(all_points[,1])
  max_col <- max(all_points[,2])
  min_row <- min(all_points[,1])
  min_col <- min(all_points[,2])
  
  plot(NA, xlim=c(min_col-2, max_col+2), ylim=c(min_row-2, max_row+2),
       type="n", xlab="", ylab="", axes=FALSE, asp=1)
  
  for(edge in maze){
    f <- edge$from
    t <- edge$to
    lines(c(f[2], t[2]), c(max_row - f[1], max_row - t[1]),
          lwd = width_path*0.5 + width_wall*0.5, col = col_wall, lend="round")
  }
  
  for(edge in maze){
    f <- edge$from
    t <- edge$to
    lines(c(f[2], t[2]), c(max_row - f[1], max_row - t[1]),
          lwd = width_path*0.5, col = col_path, lend="round")
  }
}