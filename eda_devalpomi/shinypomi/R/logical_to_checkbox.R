#' Replace a logical vector with DT code for a checkbox.
#' 
#' @param vec A boolean vector of values to be replaced by checkbox in datatables
#' @param name The name of the column to be passed to class length 1
#' @param id The identifier of the row in the table for future use
#' @param replace_na_with_false Should we replace the NA with an empty checkbox, otherwise
#' no checkbox apprears on the line
#' @returns A vector where boolean is replaced by JS code for checkbox.
logical_to_checkbox <- function(vec, name, id, replace_na_with_false =TRUE){
  if (!is.logical(vec)) stop("vec shoud be a logical")
  stopifnot(length(id)==length(vec))
  stopifnot(length(name)==1)
  if (replace_na_with_false){
    vec[is.na(vec)] <-FALSE
  }
  vec <- ifelse(vec, 
                paste0('<input type="checkbox" class ="chk-',name,'" data-id="',id,'" checked>'),
                paste0('<input type="checkbox" class ="chk-',name,'" data-id="',id,'">'))
  return(vec)
  
}  