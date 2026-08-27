#' function to create the dataset
#' 
#' runs the cumulated impact
#' plus loads or reloads rn, rna, basin
#' @note : asssigns the content of .dam_rios and .rrp in global environment
#' @param .species The species default "sat"
#' @param .path defaut ddatawd
#' @param .year defaut 2022
#' @param .dam_rios Un objet de classe `BaseEdaRiosRiversegmentsDam`
#' @param .rrp Un jeu de données de prédiction des hauteurs d'ouvrage
#' @param .reload Boolean defaut FALSE, faut il recharger les dam_rios et rrp à partir de l'environnement actuel.
#' @param .var Defaut NULL, la variable ou les variables d'ouvrages sélectionnées pour effectuer le calcul de cumul d'ouvrages avec la fonction `cumulated_dam_impact2`.
#' @returns A data.frame of rivers with columns ready for prediction.

fn_dataset_model <- function(
    .species = "sat",
    .path = ddatawd,
    .con = con,
    .year = 2022,
    .dam_rios = "dam_rios", # dam_rios
    .rrp = "rrp",
    .reload = FALSE,
    .var = NULL) {
  # Generate data
  if (!file.exists(file.path(.path, "rna.Rdata")) ||
      !file.exists(file.path(.path, "rn.Rdata")) ||
      .reload) {
   
    rna <- dbGetQuery(.con, "SELECT idsegment, seaidsegment, issea,
            altitudem, distanceseam, distancesourcem, medianflowm3ps,
            basin, riverwidthm,
            temperature, 
            temperaturejan, 
            temperaturejul, 
            wettedsurfacem2,
            wettedsurfaceotherm2, 
            lengthriverm, 
            emu, 
            slope, 
            name,
            presencesaumon, 
            region, 
            geol_type,
            wettedasurface_riverm2,
            wettedasurface_estuarym2,
            wettedasurface_lagoonm2,
            wettedasurface_reservoirm2,
            wettedasurface_lakem2,
            wettedasurface_temp_lakem2,
            coeffwettedsurfaceother
            FROM france.rn_rna_rns WHERE emu in ('FR_Bret','FR_Loir')
            ; ")
    rna$presencesaumon[is.na(rna$presencesaumon)] <- 0
    rn <- read_sf(.con, query = "SELECT idsegment, geom from france.rn_rna
       WHERE emu in ('FR_Bret','FR_Loir');")
    save(rna, file = file.path(.path, "rna.Rdata"))
    save(rn, file = file.path(.path, "rn.Rdata"))
  } else {
    load(file.path(.path, "rna.Rdata"))
    load(file.path(.path, "rn.Rdata"))
  }
  
  # on cherche les noms de bassins pour jointure avec rna
  if (!file.exists(file.path(.path, "basin.Rdata")) | .reload) {
    basin <- dbGetQuery(
      .con,
      "SELECT seaidsegment, name_basin, dist_from_gibraltar_km
            FROM eda_gerem.assoc_dbeel_rivers"
    )
    save(basin, file = file.path(.path, "basin.Rdata"))
  } else {
    load(file.path(.path, "basin.Rdata"))
  }
  
  
  
  if (.reload) {
    if (!file.exists(file.path(ddatawd, paste0(.dam_rios, ".Rdata")))) {
      stop("object .dam_rios missing, have you run copydata ?")
    } else {
      load(file.path(ddatawd, paste0(.dam_rios, ".Rdata")))
    }
    dam_rios <- get(.dam_rios)
    dam_rios <<- dam_rios
    if (!file.exists(file.path(ddatawd, paste0(.rrp, ".Rdata")))) {
      stop("object .rrp missing, have you run copydata ?")
    } else {
      load(file.path(ddatawd, paste0(.rrp, ".Rdata")))
    }
    rrp <- get(.rrp)
    rrp <<- rrp
    
    ll <- mapply(cumulated_dam_impact2,
                 year = .year,
                 MoreArgs = list(
                   object = dam_rios,
                   predicted_height = rrp,
                   pass = dam_rios@dbeel_view_pass,
                   sps = .species,
                   var = .var
                 )
    )
    # currently we run with only one year,
    # but the script is able to handle several
    # years see dam_montepomi.Rmd in edamodel/eda2.3/report/montepomi
    dam_rios@data <- bind_rows(lapply(ll, function(X) X@data))
    save(dam_rios,
         file = file.path(
           .path,
           str_c(.species, "_", .dam_rios, "_2022.Rdata")
         )
    )
  } else {
    # chargement des données de cumul d'ouvrage chargées précedemment
    load(file = file.path(.path, str_c(.species, "_", .dam_rios, "_2022.Rdata")))
  }
  dataset <- fn_dataset_model_format(
    rna. = rna,
    basin. = basin,
    dam_rios. = dam_rios,
    year. = .year,
    species. = .species,
    var. = .var
  )
  return(dataset)
}