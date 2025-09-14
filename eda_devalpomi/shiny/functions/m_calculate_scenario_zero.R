
# This function is for the shiny server_mont0.R it calculates the scenario with no dams
# it starts with dam_rios which should have been loaded when first launching the program
# It loads the model selected in param but not the bayesian model which is too big and loaded at startup.
# then makes the selection and calculation of cumulated dam impact on a subbasin.
# It will create a dummy table, based on the data selected which only contain the dams of 
# the sub basins and sets them to zero.
# New predictions are performed both for the current state (resinit) and for the 
# dummy data with dams set to zero resallzero.

# these values are returned by calculate scenario zero in newpredallzero
# density_actu <> (newpred$newpredinit$density)
# pred_n_actu <> (newpred$newpredinit$pred_n)
# delta_pred_n newpredallzero$pred_n - newpredinit$pred_n
# delta_density  newpredallzero$density - newpredinit$density
# pred_n newpredallzero$pred_n,
# density newpredallzero$density

m_calculate_scenario_zero <- function(dam_rios, newpred,  params, status){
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
