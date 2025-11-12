# This function simply updates predallzero by comparing with predactu
m_fn_delta <- function(predallzero,predactu){
  # plafond <- function(x, digits){ceiling(x*10^digits)/10^digits}
  # max_density <- predallzero %>%
  #   pull(density) %>% max() %>% plafond(2)
  predallzero <- predallzero |> inner_join(
    predactu |> select (idsegment, pred_n, density) |>
      rename(pred_n_actu = pred_n, density_actu = density),
    by = join_by(idsegment) ) |> 
    mutate(delta_density=density - density_actu,
              delta_pred_n = pred_n - pred_n_actu)
  stopifnot(all(predallzero$delta_density>=0))
  return(predallzero)
}