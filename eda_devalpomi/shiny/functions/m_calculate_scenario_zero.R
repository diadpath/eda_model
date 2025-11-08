#' Cette fonction permet de predire l'effet des ouvrages pour la situation actuelle et la situation pristine (sans ouvrage). En pratique elle reproduit le code de génération du jeu de données et de prédiction de l'effet des barrages, testé dans `test_shiny_server.R` dans les chunk `generate datasets` et `prediction` . 
#' Elle est lancée dans `shiny_server_mont1.R.`
#' Elle lance différents processus calculés par les fonctions `fn_dataset_model_basin_scenario` et `m_predict_dam_effect`. 
#' Les données des modèles delta et gamma sont chargées à partir des chaines passées en dur dans la fonction et d'un switch sur param$species pour récupérer le code de l'espèce.
#' Resinit est d'abord calculé par `fn_dataset_model_basin_scenario`
#' avec .tab_scenario = NULL dans model_scenario pour calculer la situation actuelle.
#' Il est  ensuite passé avec un .tab_scenario qui correspond à faire passer à zéro tous les po_obstruction_height.
#' Ces deux jeux de données sont utilisés pour faire les prédiction, et deux jeux de données newpredallzero et newpredinit sont créés.
#' @note Note, ces éléments permettent plus tart de calculer les éléments suivants : 
#'`density_actu <> (newpred$newpredinit$density)
#' pred_n_actu <> (newpred$newpredinit$pred_n)
#' delta_pred_n  <>  newpredallzero$pred_n - newpredinit$pred_n
#' delta_density  <>   newpredallzero$density - newpredinit$density
#' pred_n  <> newpredallzero$pred_n,
#'#'density  <> newpredallzero$density`
#' @param dam_rios. Le jeu de données des ouvrages et des segments de classe dam_rios
#' @param newpred. Une prediction avec `newpredinit` et `newpredallzero`provenant d'une prédiction 
#' précedente et passée pour éviter les recalculs
#' @param params. Une liste pouvant provenir dans shiny de la variable reactive param()
#' et contenant les éléments species, sous_bassin, year, var (e.g. `c("cs_height_10_pco30" "cs_height_14_p")`
#' et dam_rios (dam_rios_p_sp) 
#' @param status. Une valeur réactive (ReactiveValues) contenant les élements con, 
#' une connection de classe pool et connectOK un booleen correspondant à l'évaluation
#' de dbGetInfo(con)$valid
#' @returns La fonction retourne une liste avec les éléments `resinit` un jeu de 
#' données retourné par `fn_dataset_model_basin_scenario` et 
#' `newpred` lui même une liste contenant deux éléments, newpredallzero
#'  (les prédictions sans ouvrage) 
#' et newpredinit (les  predictions en l'état actuel des ouvrages).
m_calculate_scenario_zero <- function(dam_rios,
                                      newpred,
                                      params,
                                      status){
  model_gamma_string <- switch(params$species,
                               "sat" = "msat_lb_glm_gammafinal.Rdata",
                               "eel" = "TODO",
                               "ala" = NULL,
                               "lpm" = NULL
  )
  load(file.path(ddatawd, model_gamma_string))
  model_gamma <- get(gsub(".Rdata", "", model_gamma_string))
  rm("model_gamma_string")
  model_delta_string <- switch(params$species,
                               "sat" = "msat_lb_glm_deltafinal.Rdata",
                               "ala" = "mala_lb_glm_deltafinal.Rdata",
                               "eel" = "mang_lb_glm_deltafinal.RData",
                               "lpm" = "mlpm_lb_glm_deltafinal.Rdata"
  )
  load(file.path(ddatawd, model_delta_string))
  model_delta <- get(gsub(".Rdata", "", model_delta_string))
  rm("model_delta_string")
  # model habitat is loaded in global.R
  resinit <- fn_dataset_model_basin_scenario(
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
                filter(species==params$species) |>
                select(ob_id, po_presence_pass), by = join_by(ob_id))
  
  dummy_table$po_obstruction_height <- 0
  stopifnot(sum(duplicated(dummy_table$id_original))==0)
  resallzero <- fn_dataset_model_basin_scenario(
    .con = status$con,
    .sub_basin = params$sous_bassin,
    .tab_scenario = dummy_table,
    .var = params$var
  )
  
  stopifnot(sum(resallzero$dataset$cs_height_10_pco30-resinit$dataset$cs_height_10_pco30)!=0)
  

  # here if the m_calculate_scenario_zero is calculated for the first time, newppred is passed as list()
  if (length(newpred) == 0){
    newpredallzero <- m_predict_dam_effect(
      .dataset = resallzero$dataset,
      .year = params$year,
      .species = params$species,
      .model_delta = model_delta,
      .model_gamma = model_gamma,
      .model_habitat = model_habitat,
      .predict_habitat = TRUE,
      .initial_pred =  NULL)
  } else {
    newpredallzero <- m_predict_dam_effect(
      .dataset = resallzero$dataset,
      .year = params$year,
      .species = params$species,
      .model_delta = model_delta,
      .model_gamma = model_gamma,
      .model_habitat = model_habitat,
      .predict_habitat =  FALSE,
      .initial_pred = newpred$newpredallzero)  
  }
  
  newpredinit <- m_predict_dam_effect(
    .dataset = resinit$dataset,
    .year = params$year,
    .species = params$species,
    .model_delta = model_delta,
    .model_gamma = model_gamma,
    .model_habitat = model_habitat,
    .predict_habitat = FALSE,
    .initial_pred = newpredallzero
  )

  # pass some values and calculate delta...
  newpredallzero <- m_fn_delta(newpredallzero,newpredinit)
  newpred$newpredallzero <- newpredallzero
  newpred$newpredinit <- newpredinit
  newpred <- newpred
  return(list("resinit" = resinit, "newpred" = newpred))
}
