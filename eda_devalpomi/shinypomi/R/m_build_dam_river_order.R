#' Cours d'eau, distance à la mer et ordre de tri des ouvrages (#81)
#' @description Les cours d'eau sont reconstruits à partir du chaînage du RHT
#' (`nextdownidsegment`) : à chaque confluence, la branche amont drainant la plus
#' grande surface (`surfacebvm2`) continue le cours d'eau, les autres commencent un
#' nouveau cours d'eau. Le nom de l'ouvrage est celui de la rivière principale de la
#' zone hydro de son segment (`rna$name`, e.g. "la loire du beuvron (nc) à la cisse
#' (c) [K48]" -> "Loire"). Une petite branche (< 25% de la surface à la confluence)
#' ayant le même nom que la zone à la confluence est un affluent sans zone propre, nommé
#' "Affluent <cours d'eau> (km xx)" avec la distance à la mer de la confluence. Un fleuve
#' côtier sans nom prend le nom du bassin de `basins` dont il est l'exutoire, ou
#' "Fleuve côtier".
#' L'ordre est : un cours d'eau, puis ses affluents dans l'ordre des confluences (de
#' l'aval vers l'amont), chaque affluent étant suivi de ses propres affluents. Dans un
#' cours d'eau les ouvrages sont triés par distance à la mer.
#' Utilisé dans global.R, le résultat sert à trier le tableau des scénarios (server_mont2.R).
#' @param dam_rios Un objet de classe `BaseEdaRiosRiversegmentsDam` (tous les bassins)
#' @param dam_rios_shp Un objet dam_rios avec le slot shpdam (idsegment de l'ouvrage)
#' @param rna Le data.frame rna contenant les colonnes idsegment et name
#' @param basins Défaut NULL, un vecteur nommé de codes de segments (ui_mont_listbasins)
#' @return Un data.frame avec les colonnes id_original, cours_eau, distance_mer_km et ordre
m_build_dam_river_order <- function(dam_rios, dam_rios_shp, rna, basins = NULL) {
  seg <- dam_rios@data |>
    distinct(idsegment, nextdownidsegment, surfacebvm2, distanceseam, lengthm) |>
    arrange(distanceseam)
  # branche amont principale : plus grande surface de bassin versant
  o <- order(seg$nextdownidsegment, -seg$surfacebvm2)
  main_up <- seg$idsegment[o][!duplicated(seg$nextdownidsegment[o]) & !is.na(seg$nextdownidsegment[o])]
  is_main <- seg$idsegment %in% main_up
  idx_down <- match(seg$nextdownidsegment, seg$idsegment)
  # segments triés par distance à la mer, le segment aval est donc déjà traité
  river <- seg$idsegment
  for (i in seq_len(nrow(seg))) {
    if (!is.na(idx_down[i]) && is_main[i]) river[i] <- river[idx_down[i]]
  }
  seg$river <- river

  # nom de la rivière principale de la zone hydro de chaque segment
  zone <- rna$name[match(seg$idsegment, rna$idsegment)]
  zone <- sub("^(.+?) (de|du|des|d '|&|entre) .*$", "\\1", zone, perl = TRUE)
  zone <- sub("^(le|la|les|l ')\\s*", "", zone, perl = TRUE)
  zone[grepl("^c.tiers", zone)] <- NA
  uzone <- unique(zone) # toTitleCase is slow
  seg$zone_river <- tools::toTitleCase(uzone)[match(zone, uzone)]
  # Près des confluences, la zone hydro de l'affluent déborde sur quelques segments de
  # la rivière principale (e.g. Pont Cessart à Saumur sur la Loire dans la zone du
  # Thouet). Le long d'un cours d'eau, un nom sur 1 ou 2 segments encadré par un même
  # autre nom est remplacé par ce nom.
  s <- seg[!is.na(seg$zone_river), c("idsegment", "river", "distanceseam", "zone_river")]
  s <- s[order(s$river, s$distanceseam), ]
  key <- paste(s$river, s$zone_river)
  s$run <- cumsum(c(TRUE, key[-1] != key[-length(key)]))
  runs <- s[!duplicated(s$run), c("run", "river", "zone_river")]
  runs$n <- tabulate(s$run)[runs$run]
  nr <- nrow(runs)
  same_river <- c(FALSE, runs$river[-1] == runs$river[-nr]) & c(runs$river[-nr] == runs$river[-1], FALSE)
  prev_name <- c(NA, runs$zone_river[-nr])
  next_name <- c(runs$zone_river[-1], NA)
  fix <- same_river & runs$n <= 2 & prev_name == next_name
  runs$zone_river[which(fix)] <- prev_name[which(fix)]
  s$zone_river <- runs$zone_river[match(s$run, runs$run)]
  seg$zone_river[match(s$idsegment, seg$idsegment)] <- s$zone_river
  # le premier segment de chaque cours d'eau (river == idsegment) donne la confluence
  rivers <- seg[seg$river == seg$idsegment, c("river", "nextdownidsegment", "distanceseam", "lengthm", "surfacebvm2")]
  rivers$parent <- seg$river[match(rivers$nextdownidsegment, seg$idsegment)]
  # part de la surface à la confluence, une branche importante n'est pas un petit affluent
  rivers$surface_ratio <- rivers$surfacebvm2 / seg$surfacebvm2[match(rivers$nextdownidsegment, seg$idsegment)]
  # nom de la zone à la confluence (dans le cours d'eau où il se jette)
  rivers$conf_name <- seg$zone_river[match(rivers$nextdownidsegment, seg$idsegment)]
  rivers$km <- round((rivers$distanceseam - rivers$lengthm) / 1000)
  rivers$root_name <- "Fleuve côtier"
  if (!is.null(basins)) {
    is_basin <- is.na(rivers$parent) & rivers$river %in% basins
    rivers$root_name[is_basin] <- names(basins)[match(rivers$river[is_basin], basins)]
  }
  # Le nom d'un segment est celui de sa zone hydro, sauf si c'est le nom de la zone
  # à la confluence pour une petite branche (< 25% de la surface) : c'est alors un
  # affluent sans zone propre.
  # Le nom n'est pas donné par cours d'eau car à une confluence de deux branches de
  # surface proche le cours d'eau reconstruit peut passer d'une rivière à l'autre
  # (e.g. Creuse / Gartempe).
  ir <- match(seg$river, rivers$river)
  is_root <- is.na(rivers$parent[ir])
  small <- coalesce(rivers$surface_ratio[ir] < 0.25, TRUE)
  affluent <- !is_root & small &
    (is.na(seg$zone_river) | (!is.na(rivers$conf_name[ir]) & seg$zone_river == rivers$conf_name[ir]))
  seg$cours_eau <- ifelse(
    affluent,
    paste0("Affluent ", coalesce(rivers$conf_name[ir], ""), " (km ", rivers$km[ir], ")"),
    ifelse(is.na(seg$zone_river), rivers$root_name[ir], seg$zone_river)
  )

  # ordre : parcours en profondeur, affluents dans l'ordre des confluences
  # (rivers est trié par distance à la mer, les affluents aussi)
  children <- split(rivers$river, rivers$parent)
  roots <- rivers$river[is.na(rivers$parent)]
  rank <- character(nrow(rivers))
  k <- 0
  # pile : le sommet est à la fin
  stack <- character(nrow(rivers))
  for (root in roots) {
    top <- 1
    stack[1] <- root
    while (top > 0) {
      r <- stack[top]
      top <- top - 1
      k <- k + 1
      rank[k] <- r
      ch <- children[[r]]
      if (length(ch) > 0) {
        stack[top + seq_along(ch)] <- rev(ch)
        top <- top + length(ch)
      }
    }
  }
  rivers$river_rank <- match(rivers$river, rank)

  # ouvrages : segment, position sur le segment (0 = aval) et distance à la mer
  position <- dam_rios@dam_rn_dwn |>
    filter(vecteurchemin == idsegmentsource) |>
    distinct(op_id, .keep_all = TRUE) |>
    select(op_id, position_ouvrage_segment)
  dams <- dam_rios@datadam |>
    filter(is_latest_period) |>
    distinct(id_original, op_id) |>
    inner_join(sf::st_drop_geometry(dam_rios_shp@shpdam) |> distinct(op_id, .keep_all = TRUE), by = join_by(op_id)) |>
    left_join(position, by = join_by(op_id)) |>
    inner_join(seg |> select(idsegment, river, cours_eau, distanceseam, lengthm), by = join_by(idsegment)) |>
    inner_join(rivers |> select(river, river_rank), by = join_by(river)) |>
    mutate(
      distance_mer = distanceseam - lengthm * (1 - coalesce(position_ouvrage_segment, 0.5)),
      distance_mer_km = round(distance_mer / 1000, 1)
    ) |>
    arrange(river_rank, distance_mer) |>
    distinct(id_original, .keep_all = TRUE)
  dams$ordre <- seq_len(nrow(dams))
  return(as.data.frame(dams |> select(id_original, cours_eau, distance_mer_km, ordre)))
}

#' Tri d'un tableau d'ouvrages par cours d'eau et distance à la mer (#81)
#' @param dat Un data.frame avec une colonne id_original (selected_dam())
#' @param dam_river_order Le tableau créé par `m_build_dam_river_order`
#' @return dat trié, les ouvrages absents de dam_river_order sont à la fin
m_sort_dam_table <- function(dat, dam_river_order) {
  if (is.null(dat) || nrow(dat) < 2) return(dat)
  dat <- dat[order(dam_river_order$ordre[match(dat$id_original, dam_river_order$id_original)], na.last = TRUE), , drop = FALSE]
  rownames(dat) <- NULL
  return(dat)
}
