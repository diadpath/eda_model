# This function simply updates newpredallzero by comparing with newpredinit
m_fn_delta <- function(newpredallzero,newpredinit){
  # plafond <- function(x, digits){ceiling(x*10^digits)/10^digits}
  # max_density <- newpredallzero %>%
  #   pull(density) %>% max() %>% plafond(2)
  browser()
  newpredallzero$delta_density <- newpredallzero$density - newpredinit$density
  newpredallzero$delta_pred_n <- newpredallzero$pred_n - newpredinit$pred_n
  newpredallzero$pred_n_actu <- newpredinit$pred_n
  newpredallzero$density_actu <- newpredinit$density
  return(newpredallzero)
}