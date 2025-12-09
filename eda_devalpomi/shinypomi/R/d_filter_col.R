d_filter_col <- function(d, var, input) {
  vals <- d[[var]]
  inputvarname <- str_c("selectize_", var)
  input_val <- input[[inputvarname]]
  if (is.null(input_val) || identical(input_val, "")) {
    return(TRUE)
  }
  # If character, return the variable corresponding to the input
  # so far we are extracting from lists we don't want that
#    if (is.character(vals) || is.factor(vals) || is.logical(vals)) {
#      return(d[[var]] %in% input_val)
#    }
  
  # N.B. between() will remove NAs, which we probably don't
  # want to remove until the slider is considered 'active'
  # here active tests that the slider has been moved
  rng <- range(vals, na.rm = TRUE)
  active <- isTRUE(rng[1] <= input_val[1] || input_val[2] <= rng[2])
  
  if (!active) {
    return(TRUE)
  }
  
  dplyr::between(vals, input_val[1], input_val[2])
}
