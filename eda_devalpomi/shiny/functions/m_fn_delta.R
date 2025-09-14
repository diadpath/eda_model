# This function simply updates newpredallzero by comparing with newpredinit
m_fn_delta <- function(newpredallzero,newpredinit){
  # plafond <- function(x, digits){ceiling(x*10^digits)/10^digits}
  # max_density <- newpredallzero %>%
  #   pull(density) %>% max() %>% plafond(2)
  newpredallzero <- newpredallzero |> inner_join(
    newpredinit |> select (idsegment, pred_n, density) |>
      rename(pred_n_actu = pred_n, density_actu = density),
    by = join_by(idsegment) ) |> 
    mutate(delta_density=density - density_actu,
              delta_pred_n = pred_n - pred_n_actu)
  stopifnot(all(newpredallzero$delta_density>=0))
  return(newpredallzero)
}