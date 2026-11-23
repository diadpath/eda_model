#' Valid devalpomi choices of repartition and migration for each species
#'
#' The combinations are read from the structure of shiny_deval_list
#' (`[[espece]][[basin]][[repartition]][[migration]][[model_missing]]`) so that
#' the sidebar only offers combinations for which devalpomi has data (#93),
#' e.g. salmon is only calculated with the "Constant (salmo)" migration pattern
#' and has no "Transport" repartition.
#' @param ldeval_origin shiny_deval_list
#' @param basin. "Loire-Bretagne" (only basin in the app)
#' @param choices CHOICES, used to keep the order of the sidebar
#' @return a named list, one element per species with devalpomi data (currently
#' sat and eel, no data for ala and lpm), each a list with `repartition` and
#' `migration` character vectors in the order of `choices`
d_valid_choices <- function(ldeval_origin, basin. = "Loire-Bretagne", choices) {
  especes <- intersect(choices$espece, names(ldeval_origin))
  res <- lapply(especes, function(espece.) {
    ldbasin <- ldeval_origin[[espece.]][[basin.]]
    repartitions <- intersect(choices$repartition, names(ldbasin))
    migrations <- unique(unlist(lapply(repartitions, function(r) names(ldbasin[[r]]))))
    list(
      repartition = repartitions,
      migration = intersect(choices$migration, migrations)
    )
  })
  names(res) <- especes
  res
}
