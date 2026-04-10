pdev <- function(mod) {
  (mod$null.deviance - mod$deviance) / mod$null.deviance
}
