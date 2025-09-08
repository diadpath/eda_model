
m_calculate_values_for_box <- function(newpredscenario, dam_layer){
  
  pourcent_juv <- 100*round(sum(newpredscenario$delta_pred_n)/sum(newpredscenario$pred_n_actu), 2)
  dam_layer$po_presence_pass[is.na(dam_layer$po_presence_pass)] <- FALSE
  pourcent_pass <- 100 *round(sum(dam_layer$po_presence_pass)/nrow(dam_layer),2)
  vals <- list()
  vals$mean_density <-  round(mean(newpredscenario$density_actu),2) 
  vals$mean_density_pristine <- round(mean(newpredscenario$density),2)
  vals$max_density <- round(max(newpredscenario$density))
  vals$mean_gain_density <- round(mean(newpredscenario$delta_density  ), 2)
  vals$Njuv_actuel <- round(sum(newpredscenario$pred_n_actu))
  vals$Njuv_pristine <- round(sum(newpredscenario$pred_n))
  vals$pourcent_juv <- sprintf("%s%%", pourcent_juv )
  vals$pourcent_passe <- sprintf("%s%%", pourcent_pass)
  vals$nb_dam <- nrow(dam_layer)
  vals$nb_pass <- sum(dam_layer$po_presence_pass)
  return(vals)
}
