
#' Fonction pour récupérer les noms des bassins et les classer à partir de leur code
#' 
fun_bv <- function(data) {
  # noms à chercher soit dans name soit dans basin
  # use this to search in code unique(rna$basin)[grep("\\[L",unique(rna$basin))] # nolint
  
  corresp <- tibble::tribble(
    ~pattern, ~replacement, ~column,
    "[J00]", "COUESNON", "name",
    "[J01]", "COUESNON", "name",
    "[J02]", "COUESNON", "name",
    #      "[J06]","RANCE","name",
    #      "[J07]","RANCE","name",
    #      "[J08]","RANCE","name",
    "[J0]", "COTIERS", "basin",
    "[J15]", "GOUET", "name",
    "[J17]", "TRIEUX", "name",
    "[J18]", "LEFF", "name",
    "[J19]", "TRIEUX", "name",
    "[J1]", "COTIERS", "basin",
    "[J20]", "JAUDY", "name",
    "[J22]", "LEGUER", "name",
    "[J24]", "DOURON", "name",
    "[J2]", "COTIERS", "basin",
    "[J34]", "ELORN", "name",
    "[J36]", "AULNE", "name",
    "[J38]", "AULNE", "name",
    "[J3]", "COTIERS", "basin",
    "[J42]", "ODET", "name",
    "[J44]", "ODET", "name",
    "[J47]", "ELLE ISOLE", "name",
    "[J48]", "ELLE ISOLE", "name",
    "[J49]", "ELLE ISOLE", "name",
    "[J4]", "COTIERS", "basin",
    "[J5]", "BLAVET", "basin",
    "[J6]", "COTIERS", "basin",
    "[J7]", "VILAINE", "basin",
    "[J8]", "OUST", "basin",
    "[J9]", "VILAINE", "basin",
    "[L0]", "VIENNE", "basin",
    "[L1]", "VIENNE", "basin",
    "[L2]", "VIENNE", "basin",
    "[L3]", "VIENNE", "basin",
    "[L4]", "CREUSE", "basin",
    "[L5]", "GARTEMPE", "basin",
    "[L6]", "CREUSE", "basin",
    "[L7]", "VIENNE", "basin",
    "[L8]", "LOIRE", "basin",
    "[L9]", "LOIRE", "basin",
    "[K0]", "LOIRE", "basin",
    "[K12]", "ARROUX", "name",
    "[K13]", "ARROUX", "name",
    "[K1]", "LOIRE", "basin",
    "[K28]", "DORE", "name",
    "[K29]", "DORE", "name",
    "[K25]", "ALAGNON", "name",
    "[K2]", "ALLIER", "basin",
    "[K33]", "SIOULE", "name",
    "[K3]", "ALLIER", "basin",
    "[K4]", "LOIRE", "basin",
    "[K5]", "CHER", "basin",
    "[K6]", "CHER", "basin",
    "[K7]", "INDRE", "basin",
    "[M0]", "MAINE", "basin",
    "[M1]", "MAINE", "basin",
    "[M2]", "MAINE", "basin",
    "[M3]", "MAINE", "basin",
    "[M4]", "MAINE", "basin",
    "[M5]", "LOIRE", "basin",
    "[M8]", "LOIRE", "basin",
    "[M6]", "LOIRE", "basin",
    "[M7]", "SEVRE NANTAISE", "basin"
  )
  
  
  data$idbverr <- NA
  fn_replace <- function(pattern, replacement, column, .data) {
    if (class(.data)[1] == "sf") {
      .data[grepl(pattern, sf::st_drop_geometry(.data[, column]) %>% dplyr::pull(), fixed = TRUE) &
              is.na(.data$idbverr), "idbverr"] <- replacement
    } else {
      .data[grepl(pattern, .data[, column], fixed = TRUE) &
              is.na(.data$idbverr), "idbverr"] <- replacement
    }
    .data
  }
  for (i in 1:nrow(corresp)) {
    data <- fn_replace(
      pattern = corresp$pattern[i],
      replacement = corresp$replacement[i],
      column = corresp$column[i],
      .data = data
    )
  }
  
  return(data)
}