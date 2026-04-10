
fn_pourc_deviance <- function(mod) {
  d <- drop1(mod, test = "LRT") %>% arrange(Deviance)
  # meilleure variable = cs_height_10_pco30
  d$variable <- rownames(d)
  d$dev_nulle <- mod$null.deviance
  d$dev_none <- deviance(mod)
  d$pdev <- (d$dev_nulle - d$Deviance) / d$dev_nulle
  d$dev_var_pourc <- d$pdev[1] - d$pdev
  d
}
