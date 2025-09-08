
fn_quadratique <- function(vec, interaction = NULL, usepoly = FALSE) {
  stopifnot(is.character(vec))
  if (usepoly) {
    if (!is.null(interaction)) {
      vec2 <- stringr::str_c("poly(", vec, ",2)*", interaction)
    } else {
      vec2 <- stringr::str_c("poly(", vec, ",2)")
    }
  } else {
    if (!is.null(interaction)) {
      vec2 <- stringr::str_c(
        vec, "*", interaction,
        "+", str_c("I(", vec, "^2)*", interaction)
      )
    } else {
      vec2 <- stringr::str_c(vec, "+", str_c("I(", vec, "^2)"))
    }
  }
  return(vec2)
}