#' Calculate statistics by comparing the prediction of the scenario (could be the pristine scenario by default)
#' with the current scenario.#
#' @param pred the prediction (usually stored in predreact())
#' @returns a list with values mean_density_actu.... to be used for display and
#' output table summarizing the scenario.
m_calculate_values_for_box <- function(pred, dam_layer){
  if (is.null(dam_layer) |is.null(pred)) return()
  vals <- list()
  # these are values for actual situation
  vals$mean_density_actu <-  round(mean(pred$predactu$density),2) 
  vals$Njuv_actu <- round(sum(pred$predactu$pred_n))
  vals$mean_density_allzero <- round(mean(pred$predallzero$density),2)
  vals$max_density_allzero <- round(max(pred$predallzero$density),2)
  vals$mean_gain_density_allzero_rounded <- round(mean(pred$predallzero$delta_density), 2)
  vals$mean_gain_density_allzero_digits <- mean(pred$predallzero$delta_density)
  vals$Njuv_allzero <- round(sum(pred$predallzero$pred_n))
  if (is.null(pred$predscenario)) {
    vals$mean_density_scenario <- NA 
    vals$max_density_scenario <- NA
    vals$mean_gain_density_scenario_rounded <- NA
    vals$mean_gain_density_scenario_digits <- NA
    vals$Njuv_scenario <- NA
  } else {
    vals$mean_density_scenario <- round(mean(pred$predscenario$density),2) 
    vals$max_density_scenario <- round(max(pred$predscenario$density),2)
    vals$mean_gain_density_scenario_rounded <- round(mean(pred$predscenario$delta_density), 2)
    vals$mean_gain_density_scenario_digits <- mean(pred$predscenario$delta_density)
    vals$Njuv_scenario <- round(sum(pred$predscenario$pred_n))
  }

  
  pourcent_juv <- 100*round(sum(pred$predactu$pred_n)/sum(pred$predallzero$pred_n), 2)
  dam_layer$po_presence_pass[is.na(dam_layer$po_presence_pass)] <- FALSE
  pourcent_pass <- 100 *round(sum(dam_layer$po_presence_pass)/nrow(dam_layer),2)
  
  vals$pourcent_juv <- sprintf("%s%%", pourcent_juv )
  vals$pourcent_passe <- sprintf("%s%%", pourcent_pass)
  vals$nb_dam <- nrow(dam_layer)
  vals$nb_pass <- sum(dam_layer$po_presence_pass)


  return(vals)
}
