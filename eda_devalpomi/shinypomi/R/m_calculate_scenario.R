#' Calcul de l'effet d'un scénario d'effacement d'ouvrages par rapport à la situation actuelle.
#' @description Cette fonction calcule un scenario lorsqu'on passe une tablede nouvelles valeurs dans server_mont2.R. Elle doit être utilisée pour refaire le calcul des impacts cumulés sur un sous bassin.
#' Les prédictions sur le même bassin avec m_calculate_scenario_zero
#' doivent avoir été effectuées pour disposer d'un jeu de données pred avec predallzero et predactu.
#' Elle utilise une table avec des nouvelles données pour refaire la génération d'un dataset de cumuls d'ouvrages à l'aide de la fonction 
#' `fn_dataset_model_basin_scenario`.
#' Contrairement à `m_calculate_scenario_zero` cette fonction ne fera des prédictions que pour le nouveau scénario et les stocke en interne dans `resscenario` ensuite elle fait tourner 
#' m_predict_dam_effect. 
#' Elle calcule enfin l'écart entre le scénario actuel et le scénario testé à l'aide de `m_fn_delta`,
#' @param dam_rios Un objet de class dam_rios
#' @param predlist Un jeu de données généré par `m_calculate_scenario_zero` sur le meme bassin 
#' @param params Une liste pouvant provenir dans shiny de la variable reactive param()
#' et contenant les éléments species, sous_bassin, year, var (e.g. `c("cs_height_10_pco30" "cs_height_14_p")`
#' et dam_rios (dam_rios_p_sp ou dam_rios_p_ang - les calculs sont liés à la franchissabilité
#' des passes qui est pour l'instant différente entre anguilles et autres poissons.
#' @param status. Une valeur réactive (ReactiveValues) contenant les élements con, 
#' une connection de classe pool et connectOK un booleen correspondant à l'évaluation
#' de dbGetInfo(con)$valid
#' @param tab_scenario Le tableau de barrages avec les nouvelles hypothèses
#' @param name_scenario le nom du scénario
#' with all the scenarios, this list must be provided if name_scenario_ref != current
#' @returns La fonction retourne une liste avec les éléments  `pred` lui même une liste contenant trois éléments, `predallzero`  (les prédictions sans ouvrage provenance pred passé en entrée) 
#' `predactu` (les  predictions en l'état actuel des ouvrages provenance pred passé en entrée)
#' et `predscenario` qui correspond à predallzero 
#' auquel on a ajouté un calcul de `delta_pred_n` et  `delta_density` l'écart entre un scenario d'effacement et le scenario actuel, 
#' deux colonnes qui sont ajoutées aux jeux de données predscenario.
m_calculate_scenario <- function(dam_rios,
                                 predlist, 
                                 params,
                                 status,
                                 tab_scenario,
                                 name_scenario
                                 ){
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
  notify_info(sprintf("Prediction cumul ouvrages scenario : %s", name_scenario))
  resscenario <- fn_dataset_model_basin_scenario(
    .species = params$species,
    .year = params$year,
    .con = status$con,
    .sub_basin = params$sous_bassin,
    .tab_scenario = tab_scenario,
    .var = params$var
  )
  
  # here if the m_calculate_scenario_zero is calculated for the first time, newppred is passed as list()
  
  notify_info(sprintf("Prediction abondance : %s", name_scenario))
  
  predscenario <- m_predict_dam_effect(
    .dataset = resscenario$dataset,
    .year = params$year,
    .species = params$species,
    .model_delta = model_delta,
    .model_gamma = model_gamma,
    .model_habitat = model_habitat,
    .predict_habitat =  FALSE,
    .initial_pred = predlist$pred$predactu)  
  
  # pass some values and calculate delta...
  
  predscenario <- m_fn_delta(predscenario, predlist$pred$predactu)
  
  predlist$pred$predscenario <- predscenario
  
  return(predlist)
}
