d_filter_index <- function(d, input) { 
  idx <- rep(TRUE, nrow(d))
  for (var in names(d)) {
    idx <- idx & d_filter_col(d, var, input)
  }
  idx & !is.na(idx)  
}
