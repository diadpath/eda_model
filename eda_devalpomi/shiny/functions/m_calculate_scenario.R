
# This function calculates the scenario when passing a table of new values for dams in server_mont2.R
# it starts with dam_rios which should have been loaded when first launching the program
# It loads the model selected in param but not the bayesian model which is too big and loaded at startup.
# then makes the selection and calculation of cumulated dam impact on a subbasin.
# It uses the table with new values to change the values of dam with fn_dataset_model_basin_scenario
# Predictions are only done for the new scenario (i.e. unlike in m_calculate_scenario_zero which
# calculates current scenario and pristine scenario )

# these values are returned by calculate scenario zero in newpredallzero
# density_actu <> (newpred$newpredinit$density)
# pred_n_actu <> (newpred$newpredinit$pred_n)
# delta_pred_n  <>  newpredallzero$pred_n - newpredinit$pred_n
# delta_density  <>   newpredallzero$density - newpredinit$density
# pred_n  <> newpredallzero$pred_n,
# density  <> newpredallzero$density

m_calculate_scenario <- function(dam_rios, newpred,  params, status, tab_scenario){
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

  resscenario <- fn_dataset_model_basin_scenario(
    .con = status$con,
    .sub_basin = params$sous_bassin,
    .tab_scenario = tab_scenario,
    .var = params$var
  )
  
  # here if the m_calculate_scenario_zero is calculated for the first time, newppred is passed as list()
  


    newpredscenario <- m_predict_dam_effect(
      .dataset = resscenario$dataset,
      .year = params$year,
      .species = params$species,
      .model_delta = model_delta,
      .model_gamma = model_gamma,
      .model_habitat = model_habitat,
      .predict_habitat =  FALSE,
      .initial_pred = newpred$newpredinit)  

  # pass some values and calculate delta...
  newpredscenario <- m_fn_delta(newpredscenario,newpred$newpredinit)
  newpred$newpredscenario <- newpredscenario
  return(newpred)
}
