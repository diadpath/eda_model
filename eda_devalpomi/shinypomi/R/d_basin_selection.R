#' Grands ensembles of the Loire-Bretagne area (#96)
#'
#' Same zones as in Briand et al. (2015) : Loire, Bretagne and the coastal rivers
#' of Vendee (Sevre Niortaise, Lay, Vie...). Each zone is defined by the
#' seaidsegment (outlet to the sea) of its rivers, taken from basins
#' (eda_gerem.pilot_basins, saved in shinydata/basins.Rdata).
#' The Loire keeps the code of its sub basin in ui_mont_listbasins (FR214925) so
#' that it can still be used in montepomi, the other grands ensembles have codes
#' starting with "GE_" which only exist in devalpomi.
#' @param basins The table basins (columns seaidsegment and name)
#' @return A named list, one element per grand ensemble with `code` (value in
#' the sidebar), `label` and `seaidsegment` (vector of seaidsegment)
d_grands_ensembles <- function(basins) {
  loire <- "FR214925"
  list(
    list(code = loire,
         label = "Loire",
         seaidsegment = loire),
    list(code = "GE_BRETAGNE",
         label = "Bretagne",
         seaidsegment = basins$seaidsegment[basins$name == "Bretagne"]),
    list(code = "GE_VENDEE",
         label = "Côtiers vendéens & Sèvre Niortaise",
         seaidsegment = setdiff(basins$seaidsegment[basins$name == "Loire-Vendée"], loire))
  )
}

#' Choices of the sidebar basin menu, grouped in grands ensembles and sub basins
#' (#96)
#' @param grands_ensembles The list returned by d_grands_ensembles()
#' @param listbasins ui_mont_listbasins, named vector of sub basin codes
#' @return A list usable as choices in selectizeInput, with optgroups
d_basin_choices <- function(grands_ensembles, listbasins) {
  ge <- vapply(grands_ensembles, `[[`, character(1), "code")
  names(ge) <- vapply(grands_ensembles, `[[`, character(1), "label")
  # the Loire is already among the grands ensembles, not repeated in sub basins
  sub_basins <- listbasins[!listbasins %in% ge]
  sub_basins <- sub_basins[order(names(sub_basins))]
  list(
    "Tous (Loire-Bretagne)" = "",
    "Grands ensembles" = as.list(ge),
    "Sous-bassins" = as.list(sub_basins)
  )
}

#' Codes of the basin menu which only exist in devalpomi (#96)
#' @param grands_ensembles The list returned by d_grands_ensembles()
#' @param listbasins ui_mont_listbasins
#' @return Character vector of codes which are not montepomi sub basins
d_deval_only_basins <- function(grands_ensembles, listbasins) {
  ge <- vapply(grands_ensembles, `[[`, character(1), "code")
  ge[!ge %in% listbasins]
}

#' Segments (idsegment) of the basins selected in the sidebar (#96)
#'
#' For a grand ensemble the segments are those flowing to its seaidsegments, for a
#' sub basin those upstream from its outlet (ui_mont_basin_segments). Several
#' basins can be selected, the union of their segments is returned.
#' @param codes input$selectize_bassin, NULL or "" for the whole area
#' @param data The data of shiny_deval_list (one line per segment, with columns
#' idsegment and seaidsegment)
#' @param grands_ensembles The list returned by d_grands_ensembles()
#' @param basin_segments ui_mont_basin_segments (columns sous_bassin, idsegment)
#' @return NULL for the whole area, otherwise a character vector of idsegment
d_basin_segments <- function(codes, data, grands_ensembles, basin_segments) {
  codes <- codes[!is.na(codes) & codes != ""]
  if (length(codes) == 0) return(NULL)
  ge_codes <- vapply(grands_ensembles, `[[`, character(1), "code")
  segments <- lapply(codes, function(code) {
    if (code %in% ge_codes) {
      sea <- grands_ensembles[[match(code, ge_codes)]]$seaidsegment
      data$idsegment[data$seaidsegment %in% sea]
    } else if (!is.null(basin_segments)) {
      basin_segments$idsegment[basin_segments$sous_bassin == code]
    } else {
      character(0)
    }
  })
  unique(unlist(segments))
}

#' Name of the basins selected in the sidebar (#96)
#' @param codes input$selectize_bassin, NULL or "" for the whole area
#' @param choices The choices of the basin menu, from d_basin_choices()
#' @return A character string, "Loire-Bretagne" for the whole area
d_basin_label <- function(codes, choices) {
  codes <- codes[!is.na(codes) & codes != ""]
  if (length(codes) == 0) return("Loire-Bretagne")
  # codes and names of all the options of the groups (grands ensembles, sub basins)
  options <- unlist(lapply(choices[-1], function(group) unlist(group, use.names = FALSE)))
  option_names <- unlist(lapply(choices[-1], names))
  labels <- option_names[match(codes, options)]
  labels[is.na(labels)] <- codes[is.na(labels)]
  paste(labels, collapse = ", ")
}
