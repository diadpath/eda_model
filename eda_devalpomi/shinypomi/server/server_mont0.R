# this file holds the main logic of the server


# the params are identical to test_shiny_server.qmd where the server logic is tested.

# TODO check that this and ObserveEvent don't clash
# From help it should not :Another contrast between reactive expressions and observers is their execution strategy. 
# Reactive expressions use lazy evaluation; that is, when their dependencies change, 
#they don't re-execute right away but rather wait until they are called by someone else. 
#Indeed, if they are not called then they will never re-execute. In contrast, 
#observers use eager evaluation; as soon as their dependencies change, they schedule themselves to re-execute.

params <- reactive({
  # grands ensembles Bretagne and Cotiers vendeens are only available in devalpomi (#96)
  validate(need(!any(input$selectize_bassin %in% DEVAL_ONLY_BASINS), message = MSG_DEVAL_ONLY_BASIN))
  list(
    species = input$selectize_espece,
    sous_bassin = ifelse(is.null(input$selectize_bassin), "tous",input$selectize_bassin) ,
    year = 2022,
    var = case_when(input$selectize_espece =="sat" ~ c("cs_height_10_pco30","cs_height_14_p"),
                    input$selectize_espece =="eel" ~ c("cs_height_13_n", "cs_height_10_n"),
                    input$selectize_espece =="ala" ~ "cs_height_08_co30",
                    input$selectize_espece =="lpm" ~ "TODO"),
    dam_rios = ifelse(input$selectize_espece =="eel", "dam_rios_p_ang","dam_rios_p_sp"))
})

rerunmontepomi <- reactiveVal(0)

# this part is initiated for server mont2
# Currently there is the "actuel" scenario and the pristine one
list_scenario <- reactiveVal()
observe({
  req(!is.null(isolate(val_mont())))
  req(!is.null(predreact()))
  # do not launch this in the Scenario tab (here list_scenario in server_mont2.R is recalculated)
  req(input$tabsetpanel_montepomi == "Situation actuelle")
  list_scenario(list(scenario_0 = list(name = "current",
                                          pred = predreact()$pred$predactu, 
                                          density = val_mont()$mean_density_actu, 
                                          pred_n = val_mont()$Njuv_actu),
                        #pristine is the first scenario tested in server_mont_1
                        scenario_1 = list(name = "pristine",
                                          pred = predreact()$pred$predallzero,
                                          density = val_mont()$mean_density_allzero, # this is prisine
                                          pred_n = val_mont()$Njuv_allzero  # this is prisine
                        )
  ))
  
})

finished_subasin_load <- reactiveVal(TRUE)
# We want to use a pool to handle the connexion from the server.

predreact <- reactiveVal()
observe({
  rerunmontepomi() # dependency, triggers the re-evaluation of the code
  validate(need(input$nav == "montepomi", message = "Wait for montepomi"))
  validate(need(!is.null(input$selectize_espece), message = "wait selectize_espece null"))
  validate(need(!is.null(params()), message = "initialisation"))
  # If we are running scenario don't update here, unless the basin has changed
  # (e.g. back to "tous" after a scenario on a sub basin #82)
  if (!is.null(predreact()$pred$predscenario) && input$tabsetpanel_montepomi == "Scenarios" &&
      predreact()$basin == params()$sous_bassin) return()
  # if there are no changes in montepomi options don't re-run here
  if (!is.null(predreact())) {
    if (predreact()$basin == ifelse(is.null(isolate(input$selectize_bassin)), 
                                            "tous",
                                            isolate(input$selectize_bassin)) &
      predreact()$repartition == isolate(input$selectize_repartition))
      # no change no need to reload
      return()
  }
 
  # we don't want this to re-run while we're in scenario
  print("rebuilding predreact in scenario 0 \n")
  par <- params()
  
  if (is.null(isolate(input$selectize_bassin))) {
    # correspond a "tous" car Tous="", au chargement, et c'est en fait NULL
    # first load the dataset corresponding to the whole area.
    
    path <- file.path(ddatawd,
                      paste0("dataset_", par$species,"_", par$year,".Rdata"))
    if (!file.exists(path)) stop(paste("the dataset", path, "has not been created, creating it now need to run the test_shiny_server.Rmd with appropriate params"))
    load(path)
    # dataset est le jeu de données des valeurs par segment hydrographique.
    # Il contient les cumuls de hauteurs sélectionnés dans les modèles.
    # Il est généré par test_shiny_server_sp.qmd
    resinit <- list()
    resinit$dataset <- dataset
    resinit$dam_rioss <- dam_rios
    # dam_rios est un object de classe BaseEdaRiosRiversegmentsDam avec l'ensemble
    # des attributs chargés, le chargement et les calculs sont fait dans dam_montepomi.Rmd
    # qui stocke deux objets dam_rios_p_sp : les cumuls pour ALA, SAT, et LPM
    # et dam_rios_p_ang les cumuls pour les anguilles dans eda_model/eda2.3/report/montepomi/data.
    # (note les calculs sont différnents car les franchissabilités des passes sont differentes
    # pour l'instant on applique la même franchissabilité à Saumon Alose et Lamproie, voir
    # si on crée un jeu de données par espèce dans dam_montepomi.Rmd
    # Cet objet (dam_rios) est copié dans ddatawd "C:/workspace/eda_model/eda_devalpomi/shinypomi/shinydata"
    # lorsqu'on lance le chunk copydata dans le test_shiny_server_sp.qmd 
    # chargement des predictions pour tous les barrages a zezo voir test_shiny_server
    # pred est une liste avec predactu and predzero
    path <- file.path(ddatawd,
                      paste0("pred_", par$species,"_", par$year,".Rdata"))
    if (!file.exists(path)) stop(paste("the dataset", path, "has not been created, creating it now
                                        need to run the test_shiny_server_<sp>.Rmd with appropriate params"))
    load(path)
    
    if (!"predallzero" %in% names(pred)) stop("Internal error, pred should
        be a list with two elements, predallzero the pristine production, and predactu, the actual production. This list is currently genenated in chunk prediction_loire_bretagne in test_shiny_server_<sp>.qmd")
    # Assigning reactiveVal
    predreact <- list("resinit" = resinit, 
                      "pred" = pred, 
                      "basin" = ifelse(is.null(isolate(input$selectize_bassin)), "tous", isolate(input$selectize_bassin)),
                      "repartition" = isolate(input$selectize_repartition))
  }  else { # selection d'un bassin
    show_spinner()
    finished_subasin_load(FALSE)
    # running with current dams
    # resinit is reset to the whole basin
    resinit <- list()
    resinit$dam_rioss <- dam_rios
    notify_info(sprintf("Calcul cumuls ouvrage pour : %s", par$sous_bassin))
    predreact <- m_calculate_scenario_zero(dam_rios, 
                                           predreact(),
                                           par, 
                                           status,
                                           habitat_source = "1")
    predreact$repartition = isolate(input$selectize_repartition)
    # uses fn_dataset_model_basin_scenario to restrict to the subbasin
    finished_subasin_load(TRUE)
    hide_spinner()
  } # end else 
  predreact(predreact)
})



val_mont <- reactiveVal()
#  the change in val_mont is triggered by the change of predreact()
observe({
  validate(need(input$nav == "montepomi", message = "Wait for montepomi"))
  # there are some reactive issues in server_mont2 so im re-running this same process.
  # # this is to avoid running it twice.
  req(input$tabsetpanel_montepomi == "Situation actuelle")
  val_mont <- m_calculate_values_for_box(pred = predreact()$pred,
                                         dam_layer = layer_data()$dam_layer)
  val_mont(val_mont)
})


# the change in layer_data is triggered by the change of predreact()

layer_data <- reactiveVal()
# create layer_data, with is a list containing dam_data, and dam_layer
# # this one will change with the content of predreact()
observe({
  # same guard as server_both1.R: without this, switching to a species whose
  # individual dam effect hasn't been computed crashes with a cryptic
  # "no applicable method for 'select' applied to an object of class NULL"
  # (result_per_dam_sp[[species]] is NULL, so m_create_layer_data's internal
  # select() on it fails) instead of a clear, actionable message
  if (is.null(result_per_dam_sp[[params()$species]])) {
    stop(sprintf("You need to run the assessement of individual dam effect for %s,
                  run Rmarkdown/individual_dam_effect.qmd for this species", params()$species))
  }
  layer_data(m_create_layer_data(.result_per_dam = result_per_dam_sp[[params()$species]],
                                    .dam_rios_shp = dam_rios_shp,
                                    .params = params(),
                                    predreact()))
})










