#' Creation du jeu de données pour la prédiction de l'effet cumulé des ouvrages.
#'
#' Selection du sous bassin ou bassin et passage des données du scenario. Puis lancement `fn_dataset_model_format`.
#'
#'=> Chargement des données
#'
#'Cette fonction commence par charger rn et rna à partir des Rdata.
#'Pour ce qui est dam_rios et rrp, ils sont chargés à partir de .globalenv  à moins que .reload soit TRUE.
#'Elle fitre l'année à l'année en cours (normalement ce n'est plus nécessaire car `dam_rioss@datadam` qui a été sauvé ).
#'
#'=> Chargement des données du sous bassin.
#'
#'Lorsque .subbasin n'est pas nul, alors il y une première requète pour vérifier si le bassin est un bassin côtier (issea= TRUE).
#' Si c'est un bassin côtier, alors c'est facile on va chercher dans la table tous les bassins ayant le même seaidsegment.
#' Si ce n'est pas un bassin côtier, alors il faut aller utiliser une fonction qui prends un peu plus de temps, `france.upstream_segments_rn(the_sub_basin)`. 
#'
#'=> Filtration des données sur le sous bassins, pour les données ouvrage @datadam, les idsegments @data et les idsegments aval @damrndown . Filtration également sur @dbeel_view_pass sur l'espèce en cours.
#'                                       
#'=> Remplacement des données de hauteur d'ouvrage à partir des données dans .tab_scenario   `.tab_scenario` pour `po_obstruction_height` et `hpred` 
#' @note  Note pour fn_dataset_model_basin_scenario le paramètre `basin`dans fn_dataset_model_format() est null quand cette fonction est passée à partir de fn_dataset_model_basin_scenario car elle joint dam_rios.@data qui est déjà diminué. 
#' @param .species defaut "sat"
#' @param .path defaut ddatawd
#' @param .year defaut 2022
#' @param .sub_basin Defaut NULL, le code du sous bassin
#' @param .tab_scenario Defaut NULL un tableau de données d'ouvrages avec les colonnes id, id_original, op_placename, po_obstruction_height, po_presence_pass
#' @param .var Defaut NULL, la variable ou les variables d'ouvrages sélectionnées pour effectuer le calcul de cumul d'ouvrages avec la fonction `cumulated_dam_impact2`.
#' @param .dam_rios Un objet de classe `BaseEdaRiosRiversegmentsDam`
#' @param .rrp Un jeu de données de prédiction des hauteurs d'ouvrage
#' @param   .reload Boolean defaut FALSE, faut il recharger les dam_rios et rrp à partir de l'environnement actuel.
#' @return Une liste avec dataset, le dataset prédict, dam_rioss (dam_rios subset) le jeu de données ouvrage **réduit au bassin sélectionné** et rrps (rrp subset) le jeu de données de prédiction 
#'des hauteurs d'ouvrages **réduit au bassin sélectionné** 
#'@seealso [fn_dataset_model()] pour générer le jeu de données sur tous les bassins et  [fn_dataset_model_format()] utilisé par les deux fonctions pour générer les variables nécessaires au modèle de prédiction
# params$sous_bassin = "FR212340"
# params$sous_bassin = "FR219530" # Allier
# .sub_basin <- c("FR232538", "FR226479")
# function to create the dataset using both
# filter to the basin and passing a table with new dam hypotheses `.tab_scenario`for pass and height and rrp the predicted height

#' this function uses the dam_rios and rrp from globalenv unless .reload
#' is TRUE, then it will load datawd, .dam_rios
#' it filters the  year to .year (no more duplicated `dam_rioss@datadam`) and the species to .species in dbeel_view_pass
fn_dataset_model_basin_scenario <- function(
    .species = "sat",
    .path = ddatawd,
    .con = con,
    .year = 2022,
    .sub_basin = NULL,
    .tab_scenario = NULL,
    .var = NULL,
    .dam_rios="dam_rios",
    .rrp="rrp",
    .reload =FALSE) {
  # chargement rn et rna
  message(sprintf("Calculation of scenario for %s", .species))
  if (!file.exists(file.path(.path, "rna.Rdata")) ||
      !file.exists(file.path(.path, "rn.Rdata"))
  ) {
    stop("rn, and rna should have been loaded to Rdata while running fun_dataset_model,
        run fn_dataset_model first")
  } else {
    load(file.path(.path, "rna.Rdata"))
    load(file.path(.path, "rn.Rdata"))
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
  }
  
  # le bassin est nécessaire car il contient la distance à Gibraltar (pour l'anguille)
  # 
  if (!file.exists(file.path(.path, "basin.Rdata"))) {
    stop("basin should have been loaded to Rdata while running fun_dataset_model,
        run fn_dataset_model first")
  } else {
    load(file.path(.path, "basin.Rdata"))
  }
  
  
  # chargement du sous bassin
  ## test pour voir si l'idsegment du .sub_basin est un seaidsegment
  if (!is.null(.sub_basin)) {
    issea <- dbGetQuery(
      conn = .con,
      glue_sql("SELECT issea from france.rn
            where idsegment IN ({vals*})",
               vals = .sub_basin,
               .con = .con
      )
    )
    # if only one of the basin is at sea, then load all basin otherwise
    # just select seaidsegments
    
    issea <- all(issea)
    # TODO download these tables to speed up process
    # check indexes to speed up queries
    if (issea) {
      idsegment <- dbGetQuery(
        conn = .con,
        glue_sql("SELECT idsegment
            FROM france.rn
            where seaidsegment IN ({vals*})",
                 vals = .sub_basin,
                 .con = .con
        )
      )
      idsegment <- idsegment$idsegment
    } else {
      idsegment <- tibble()
      seaidsegment <- vector()
      for (sub in 1:length(.sub_basin)) {
        idsegmentup <- dbGetQuery(
          .con,
          glue_sql("SELECT * from france.upstream_segments_rn({the_sub_basin})
            ",
                   the_sub_basin = .sub_basin[sub],
                   .con = .con
          )
        )
        idsegment <- bind_rows(idsegment, idsegmentup)
        idsegmentdown <- dbGetQuery(
          .con,
          glue_sql("SELECT * FROM dbeel_rivers.downstream_segments_rn({the_sub_basin})
            ",
                   the_sub_basin = .sub_basin[sub],
                   .con = .con
          )
        )
        
        idsegment <- bind_rows(idsegment, idsegmentdown)
      }
      idsegment <- idsegment |>
        rename("idsegment" = "_idsegment") |>
        distinct(idsegment) |>
        pull(idsegment)
    } # end issea
    if (length(idsegment) == 0) {
      stop(sprintf("No segment found for .sub_basin %s, check the sub basin code", paste(.sub_basin, collapse = ", ")))
    }


    # filtration des ouvrage, idsegment, et idsegments aval sur le sous bassin
    # dam_rioss (dam_rios with subbasin and possibly scenario)
    dam_rioss <- dam_rios
    dam_rioss@data <- dam_rioss@data[dam_rioss@data$idsegment %in% idsegment, ]
    dam_rioss@dam_rn_dwn <- dam_rioss@dam_rn_dwn[
      dam_rioss@dam_rn_dwn$idsegmentsource %in% dam_rioss@data$idsegment,
    ]
    dam_rioss@datadam <- dam_rioss@datadam[dam_rioss@datadam$op_id %in% dam_rioss@dam_rn_dwn$op_id, ]
    # here we need to replace the values of height and pass
    # they will be in a new column named po_obstruction_height_new
    # the old ones will be in po_obstruction_heigth_old
    rrps <- rrp[rrp$ob_id %in% dam_rioss@datadam$ob_id, ]
  } else {
    message(".sub_basin is null, calculation on the whole basin")
    dam_rioss <- dam_rios
    rrps <- rrp
  }
  # in any case we filter out the year and the species in dbeel_view_pass
  # so 
  dam_rioss@datadam <- dam_rioss@datadam |>
    filter(strptime(str_c(.year, "-01-01"), format = "%Y-%m-%d")
           %within% interval(start = as.POSIXlt(ob_starting_date), end = as.POSIXlt(ob_ending_date)) &
             (strptime(str_c(.year, "-01-01"), format = "%Y-%m-%d") != as.POSIXlt(ob_ending_date))) # 26226
  dam_rioss@dbeel_view_pass <- dam_rioss@dbeel_view_pass |>
    filter(species == convert_code_to_species(.species))
  
  if (!is.null(.tab_scenario)) {
    # la valeur venant de .tab_senario devient po_obstruction_height_new
    dam_rioss@datadam <- left_join(dam_rioss@datadam,
                                   .tab_scenario |>
                                     select(id_original, po_obstruction_height) |>
                                     rename(po_obstruction_height_new = po_obstruction_height),
                                   by = join_by(id_original)
    ) |>
      # l'ancienne valeur devient po_obstruction_height_old
      # et je ne change que les valeurs qui viennent de .tab_scenario
      mutate(
        po_obstruction_height_old = po_obstruction_height,
        po_obstruction_height = ifelse(is.na(po_obstruction_height_new),po_obstruction_height_old,
                                          po_obstruction_height_new)
      )
    # this one is for predicted data, when we say that hpred (which is produced)
    # for missing data is now po_obstruction_height.
    # If theres is no new dam coming from .tab_scenario, then 
    # we need to keep the old hpred (same as above)
    rrps <- left_join(rrps |> rename(hpred_old = hpred),
                      .tab_scenario |>
                        select(id_original, po_obstruction_height) |>
                        rename(hpred_new = po_obstruction_height),
                      by = join_by(id_original)
    )  |>
      mutate(
        hpred = ifelse(is.na(hpred_new) , hpred_old, hpred_new))
    # In this view we have several ob_id, and repeated values of id_original
    # so the replacement from the .tab_scenario will be made for all the ob_id
    # even if in the end cumulated_dam_impact2 just selects the latest year.
    dam_rioss@dbeel_view_pass <- left_join(dam_rioss@dbeel_view_pass,
                                           .tab_scenario |>
                                             select(id_original, po_presence_pass) |>
                                             rename(po_presence_pass_new = po_presence_pass),
                                           by = join_by(id_original)
    ) |>
      mutate(
        po_presence_pass_old = po_presence_pass,
        po_presence_pass = ifelse(is.na(po_presence_pass_new), 
                                  po_presence_pass_old,
                                  po_presence_pass_new)
      )
  }
  ll <- mapply(cumulated_dam_impact2,
               year = .year,
               MoreArgs = list(
                 object = dam_rioss,
                 predicted_height = rrps,
                 pass = dam_rioss@dbeel_view_pass,
                 sps = .species,
                 var = .var
               )
  )
  
  dam_rioss@data <-
    bind_rows(lapply(ll, function(X) X@data))
  dataset <- fn_dataset_model_format(
    rna. = rna,
    basin. = basin,
    dam_rios. = dam_rioss,
    year. = .year,
    species. = .species,
    var. = .var
  )
  stopifnot(sum(duplicated(dam_rioss@datadam$id_original)) == 0)
  return(list(dataset = dataset, dam_rioss = dam_rioss, rrps = rrps))
}