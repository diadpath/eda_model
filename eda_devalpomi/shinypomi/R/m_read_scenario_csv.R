#' Lecture d'un tableau de scénario en csv (#86)
#' @description Les fichiers sont écrits en CP1252 avec write.csv2 (format Excel français),
#' mais un fichier réenregistré avec Excel prend le séparateur de liste régional de
#' l'utilisateur ("," ou ";"). Le séparateur est donc recherché dans la ligne d'en-tête.
#' @param file_path Le chemin du fichier
#' @return Un data.frame
m_read_scenario_csv <- function(file_path) {
  header <- readLines(file_path, n = 1, warn = FALSE, encoding = "latin1")
  if (grepl(";", header)) {
    dat <- read.csv2(file_path, fileEncoding = "CP1252")
  } else {
    dat <- read.csv(file_path, fileEncoding = "CP1252")
  }
  # cours_eau et distance_mer_km sont enregistrés pour information (#81) mais
  # recalculés à l'affichage, ils ne font pas partie de selected_dam()
  dat <- dat[, !colnames(dat) %in% c("cours_eau", "distance_mer_km"), drop = FALSE]
  # hauteur restée en texte dans Excel (e.g. 0.1 dans un fichier avec virgule décimale)
  if (is.character(dat$po_obstruction_height)) {
    dat$po_obstruction_height <- as.numeric(gsub(",", ".", dat$po_obstruction_height))
  }
  return(dat)
}
