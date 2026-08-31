#' Prediction de l'effet des ouvrages pour la situation actuelle et la situation pristine (sans ouvrage)
#' @description  En pratique la fonction reproduit le code de génération du jeu de données et de prédiction de l'effet des barrages, testé dans `test_shiny_server.R` dans les chunk `generate datasets` et `prediction` . 
#' Elle est lancée dans `shiny_server_mont1.R.`
#' Elle lance différents processus calculés par les fonctions `fn_dataset_model_basin_scenario` et `m_predict_dam_effect`. 
#' Les données des modèles delta et gamma sont chargées à partir des chaines passées en dur dans la fonction et d'un switch sur param$species pour récupérer le code de l'espèce.
#' Resinit est d'abord calculé par `fn_dataset_model_basin_scenario`
#' avec .tab_scenario = NULL dans model_scenario pour calculer la situation actuelle.
#' Il est  ensuite passé avec un .tab_scenario qui correspond à faire passer à zéro tous les po_obstruction_height.
#' Ces deux jeux de données sont utilisés pour faire les prédiction, et deux jeux de données predallzero et predactu sont créés.
#' @note 
#' Ces éléments permettent plus tard de calculer les éléments suivants : 
#' 
#' - density_actu <> (pred$predactu$density)
#' - pred_n_actu <> (pred$predactu$pred_n)
#' - delta_pred_n  <>  predallzero$pred_n - predactu$pred_n
#' - delta_density  <>   predallzero$density - predactu$density
#' - pred_n  <> predallzero$pred_n
#' - density  <> predallzero$density
#' 
#' @param dam_rios Le jeu de données des ouvrages et des segments de classe dam_rios
#' @param predlist Une prediction avec resinit et pred contenant au moins `predactu` et `predallzero`provenant d'une prédiction 
#' précedente et passée pour éviter les recalculs
#' @param params Une liste pouvant provenir dans shiny de la variable reactive param()
#' et contenant les éléments species, sous_bassin, year, var (e.g. `c("cs_height_10_pco30" "cs_height_14_p")`
#' et dam_rios (dam_rios_p_sp) 
#' @param status Une valeur réactive (ReactiveValues) contenant les élements con, 
#' une connection de classe pool et connectOK un booleen correspondant à l'évaluation
#' de dbGetInfo(con)$valid
#' @param habitat_source la source de l'habitat, defaut 1 (current habitat). Valeurs possibles
#' `"1","2","all"` "2" selectionne l'habitat historique (pristine) 2 et l'habitat 1 (en cours). "All" prend tout, y
#' compris les zones 0, c'est OK pour l'anguille mais probablement pas pour les autres
#' espèces.
#' @returns La fonction retourne une liste avec les éléments `resinit` un jeu de 
#' données retourné par `fn_dataset_model_basin_scenario` et 
#' `pred` lui même une liste contenant deux éléments, predallzero
#'  (les prédictions sans ouvrage) 
#' et predactu (les  predictions en l'état actuel des ouvrages).
m_calculate_scenario_zero <- function(dam_rios,
                                      predlist,
                                      params,
                                      status,
                                      habitat_source = "1"){
  model_gamma_string <- switch(params$species,
                               "sat" = "msat_lb_glm_gammafinal.Rdata",
                               "eel" = "mang_lb_glm_gammafinal.Rdata",
                               "ala" = NULL,
                               "lpm" = NULL
  )
  if (! is.null(model_gamma_string)){
    load(file.path(ddatawd, model_gamma_string))
    model_gamma <- get(gsub(".Rdata", "", model_gamma_string))
  }  

  rm("model_gamma_string")
  model_delta_string <- switch(params$species,
                               "sat" = "msat_lb_glm_deltafinal.Rdata",
                               "ala" = "mala_lb_glm_deltafinal.Rdata",
                               "eel" = "mang_lb_glm_deltafinal.Rdata",
                               "lpm" = "mlpm_lb_glm_deltafinal.Rdata"
  )
  load(file.path(ddatawd, model_delta_string))
  model_delta <- get(gsub(".Rdata", "", model_delta_string))
  rm("model_delta_string")
  # model habitat is loaded in global.R
  if (shiny::isRunning()) {
  shinybusy::notify_info(sprintf("Prediction actuel"),timeout = 2000)
  }
  
  resinit <- fn_dataset_model_basin_scenario(
    .species = params$species,
    .con = status$con,
    .sub_basin = params$sous_bassin,
    .tab_scenario = NULL,
    .var = params$var,
    .dam_rios = dam_rios,
    .rrp = rrp
  )
  # running with all dams set to zero
  # this will get rid of duplicated values over time
  # dummy_table currnenty puts height to zero and does not touch the pass
  dummy_table <- resinit$dam_rioss@datadam |>
    filter(is_latest_period) |>
    select(id_original, ob_id, po_obstruction_height) |>
    left_join(resinit$dam_rioss@dbeel_view_pass |> 
                filter(species == params$species) |>
                select(ob_id, po_presence_pass), by = join_by(ob_id))
  
  dummy_table$po_obstruction_height <- 0
  stopifnot(sum(duplicated(dummy_table$id_original)) == 0)
  if (shiny::isRunning()) notify_info(sprintf("Prediction h=0"),timeout = 2000)
  resallzero <- fn_dataset_model_basin_scenario(
    .species = params$species,
    .con = status$con,
    .sub_basin = params$sous_bassin,
    .tab_scenario = dummy_table,
    .var = params$var
  )
  stopifnot(sum(resallzero$dataset[, params$var] - resinit$dataset[, params$var]) != 0)
  
  if (shiny::isRunning()) notify_info(sprintf("Modele abondance"),timeout = 2000)
  # here if the m_calculate_scenario_zero is calculated for the first time, newppred is passed as list()
  if (length(predlist$pred) == 0) {
    predallzero <- m_predict_dam_effect(
      .dataset = resallzero$dataset,
      .year = params$year,
      .species = params$species,
      .model_delta = model_delta,
      .model_gamma = model_gamma,
      .model_habitat = model_habitat,
      .predict_habitat = TRUE,
      .habitat_source = habitat_source,
      .initial_pred =  NULL)
  } else {
    predallzero <- m_predict_dam_effect(
      .dataset = resallzero$dataset,
      .year = params$year,
      .species = params$species,
      .model_delta = model_delta,
      .model_gamma = model_gamma,
      .model_habitat = model_habitat,
      .predict_habitat =  FALSE,
      .habitat_source = habitat_source,
      .initial_pred = predlist$pred$predallzero)  
  }
  
  predactu <- m_predict_dam_effect(
    .dataset = resinit$dataset,
    .year = params$year,
    .species = params$species,
    .model_delta = model_delta,
    .model_gamma = model_gamma,
    .model_habitat = model_habitat,
    .predict_habitat = FALSE,
    .habitat_source = habitat_source,
    .initial_pred = predallzero
  )

  # pass some values and calculate delta...
  predallzero <- m_fn_delta(predallzero, predactu)
  return(list("resinit" = resinit, 
              "pred" = list("predallzero" = predallzero,
                            "predactu" = predactu),
              "basin" = params$sous_bassin))
}
