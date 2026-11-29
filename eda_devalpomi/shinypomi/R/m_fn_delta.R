#' This function simply updates a prediction by comparing with predactu
#'@param pred A prediction, for instance the prisine production predallzero
#'@param predact The current production
#'@return The pred dataset with four new columns, pred_n_actu the prediction for the actual production
#' density_actu the density for the actual production, delta_pred_n the difference of production between
#' the current scenario (pred) and the actu production, and delta_density the change in density compared
#' to the actual situation.
m_fn_delta <- function(pred,
                       predactu){
  # plafond <- function(x, digits){ceiling(x*10^digits)/10^digits}
  # max_density <- predallzero %>%
  #   pull(density) %>% max() %>% plafond(2)
  pred <- pred |> inner_join(
    predactu |> select (idsegment, pred_n, density) |>
      rename(pred_n_actu = pred_n, density_actu = density),
    by = join_by(idsegment) ) |> 
    mutate(delta_density=density - density_actu,
              delta_pred_n = pred_n - pred_n_actu)
  stopifnot(all(pred$delta_density >= 0))
  return(pred)
}