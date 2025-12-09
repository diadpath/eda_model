#' Filter function to return only one dam from the dataset
#' @param ldeval the list with deval data coming from a reactive value
#' @param op_id. the code of the observation place
#' @return A table hppdam with only one line
d_getdam <-function(ldeval, op_id.){
  tablehppdam <- 	 ldeval$tablemortalitydam %>% 
    filter(op_id_pere==op_id.) 
  return(tablehppdam)		
}