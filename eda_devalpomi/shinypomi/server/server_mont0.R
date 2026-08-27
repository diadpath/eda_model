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
predreact <- reactiveVal()
dam_data <- reactiveVal()
dam_layer <- reactiveVal()
list_scenario <- reactiveVal()
finished_subasin_load <- reactiveVal(TRUE)
# We want to use a pool to handle the connexion from the server.

load_database <- function(serveur_postgres, status) {	
  # Define pool handler by pool on global level
  # Options for setting up the connexion
  # browser()
  if (serveur_postgres == "localhost"){
    options(eda.dbname = cred$dbnameeda,
            eda.host= cred$hostlocal,
            eda.password= cred$passwordlocal,
            eda.user= cred$userlocal,
            eda.port= 5432)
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






