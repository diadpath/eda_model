# this file holds the main logic of the server


# the params are identical to test_shiny_server.qmd where the server logic is tested.

# TODO check that this and ObserveEvent don't clash
# From help it should not :Another contrast between reactive expressions and observers is their execution strategy. 
# Reactive expressions use lazy evaluation; that is, when their dependencies change, 
#they don't re-execute right away but rather wait until they are called by someone else. 
#Indeed, if they are not called then they will never re-execute. In contrast, 
#observers use eager evaluation; as soon as their dependencies change, they schedule themselves to re-execute.

params <- reactive({
  list(
    species = input$selectize_espece,
    sous_bassin = ifelse(input$selectize_bassin == "tous",NULL, input$selectize_bassin),
    year = 2022,
    var = case_when(input$selectize_espece =="sat" ~ c("cs_height_10_pco30","cs_height_14_p"),
                    input$selectize_espece =="eel" ~ c("cs_height_13_n", "cs_height_10_n"),
                    input$selectize_espece =="ala" ~ "cs_height_08_co30",
                    input$selectize_espece =="lpm" ~ "TODO"),
    dam_rios = ifelse(input$selectize_espece =="eel", "dam_rios_p_ang","dam_rios_p_sp"))
})

vals <- reactive(
  list(
  Njuv_actuel= 0,
  Njuv_scenario= 0,
  mean_density= 0,
  mean_density_scenario = 0,
  mean_gain_density = 0,
  nb_dam = 0,
  nb_pass = 0,
  pourcent_juv="0%",
  pourcent_passe="0%"))
# TODO see how to load this dynamically at initialisation

status <- reactiveValues(
  con = NULL,
  connectOK = FALSE
)



resinit <- reactiveValues()
resfinal <- reactiveValues()

dam_data <- reactiveVal()
dam_layer <- reactiveVal()
list_scenario <- reactiveVal()
finished_subasin_load <- reactiveVal(TRUE)
# We want to use a pool to handle the connexion from the server.

#predreact <- reactiveVal()
predreact <- reactive({
  validate(need(input$nav == "montepomi", message = "Wait for montepomi"))
  validate(need(!is.null(input$selectize_espece), message = "wait selectize_espece null"))
  validate(need(!is.null(params()), message = "initialisation"))
  par <- params()
  
  if (is.null(input$selectize_bassin)) {
    # correspond a "tous" car Tous="", au chargement, et c'est en fait NULL
    # first load the dataset corresponding to the whole area.
    
    path <- file.path(ddatawd,
                      paste0("dataset_", par$species,"_", par$year,".Rdata"))
    if (!file.exists(path)) stop(paste("the dataset", path, "has not been created, creating it now need to run the test_shiny_server.Rmd with appropriate params"))
    load(path)
    # dataset est le jeu de données des valeurs par segment hydrographique.
    # Il contient les cumuls de hauteurs sélectionnés dans les modèles.
    # Il est généré par test_shiny_server_sp.qmd
    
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
    predreact <- list("resinit" = resinit, "pred" = pred, "basin" = par$sous_bassin)
  }  else { # selection d'un bassin
    show_spinner()
    finished_subasin_load(FALSE)
    # running with current dams
    # resinit is reset to the whole basin
    resinit$dam_rioss <- dam_rios
    notify_info(sprintf("Calcul cumuls ouvrage pour : %s", par$sous_bassin))
    predreact <- m_calculate_scenario_zero(dam_rios, 
                                    predreact(),
                                    par, 
                                    status,
                                    habitat_source = "1")
    # uses fn_dataset_model_basin_scenario to restrict to the subbasin
    finished_subasin_load(TRUE)
    hide_spinner()
  } # end else 
  predreact
  })




# TODO rename consistently 
vals <- reactive({
  validate(need(input$nav == "montepomi", message = "Wait for montepomi"))
  validate(need(!is.null(dam_layer()), "initialisation"))
  validate(need(!is.null(predreact()), "initialisation"))
  m_calculate_values_for_box(predactu = predreact()$pred$predactu, 
                                   predscenario = predreact()$pred$predallzero,
                                   dam_layer = dam_layer())
})


load_database <- function(serveur_postgres, status) {	
  # Define pool handler by pool on global level
  # Options for setting up the connexion
  # browser()
  if (serveur_postgres == "localhost") {
    options(
      eda.dbname = cred$dbnameeda,
      eda.host = cred$hostlocal,
      eda.password = cred$passwordlocal,
      eda.user = cred$userlocal,
      eda.port = 5432
    )
  } else {
    if (!exists("mainpass")) stop("mainpass must be provided, configure R at startup")
    # test connexion to server
    test_server <- function(host) {
      status <- system2("ping", args = host, stdout = FALSE, stderr = FALSE)
      return(status == 0)
    }
    chosen_host <- decrypt_string(cred$hostdistant, mainpass)
    
    if (test_server(chosen_host)) {
      options(
        eda.dbname = cred$dbnameeda,
        eda.host = chosen_host,
        eda.password = decrypt_string(cred$passworddistant, mainpass),
        eda.user = decrypt_string(cred$userdistant, mainpass),
        eda.port = cred$port
      )
    } else {
      stop(paste("No ping to server :", chosen_host))
    } 

  } 
  con <- pool::dbPool(
    drv = RPostgres::Postgres(),
    dbname = getOption("eda.dbname"),
    host = getOption("eda.host"),
    port = getOption("eda.port"),
    user = getOption("eda.user"),
    password = getOption("eda.password"),
    bigint = "integer",
    minSize = 0,
    maxSize = 2
  )
  t <- tryCatch(
    {
      dbGetQuery(con, "select idsegment from france.rn limit 1")
    },
    error = function(e) "connexion error"
  )
  if (t == "connexion error") {
    textoutput <- paste("Connexion error")
    status$con <- NULL
    status$connectOK <- FALSE
  } else {
    status$con <- con
    status$connectOK <- dbGetInfo(con)$valid
  }
}

load_database(serveur_postgres, status)

output$text_output_dbconnexion <- renderText({
  if (status$connectOK) {
    return("Connecté")
  } else {
    return("Probleme de connexion")
  }
})






