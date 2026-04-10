#' Filter function to return only one dam from the dataset
#' @param input the list of shiny input
#' @param ldeval_origin the list with deval data initially loaded
#' @param op_id. the code of the observation place
#' @note currently restricted to "Loire-Bretagne"
#' @return A table hppdam with only one line filtered to dams without parent (op_op_id is NA)
d_getdamorigin <-function(input, ldeval_origin, op_id.){
  tablehppdamorigin <- 	 ldeval_origin[[input$selectize_espece]][["Loire-Bretagne"]]$tablehppdbeel %>% filter(op_id==op_id.) %>%
    filter(is.na(op_op_id)) 
  return(tablehppdamorigin)		
}