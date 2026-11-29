# This file contains the server logic for both mont1 and deval1

# # Mapping from input id name to updating input function
input_discrete_vars <- list(
  selectize_espece = updateSelectInput,
  selectize_secteur = updateSelectInput,
  selectize_migration = updateSelectInput,
  selectize_repartition = updateSelectInput,
  selectize_ouvrages_potentiels = updateSelectInput
)

# Only offer the migration and repartition available in devalpomi for the
# selected species (#93), so an impossible combination (e.g. salmon with an eel
# migration pattern) can't be chosen instead of being rejected afterwards.
observeEvent(input$selectize_espece, {
  valid <- DEVAL_CHOICES[[input$selectize_espece]]
  # no devalpomi data for this species (ala, lpm): the sidebar is left as is,
  # devalpomi displays a message instead (server_deval0.R)
  if (is.null(valid)) return()
  update_to_valid <- function(inputId, valid_choices) {
    selected <- input[[inputId]]
    if (!isTRUE(selected %in% valid_choices)) {
      # the outputs must not run with the old (invalid) value while the new
      # one is sent back by the browser
      freezeReactiveValue(input, inputId)
      selected <- valid_choices[1]
    }
    updateSelectizeInput(session, inputId, choices = valid_choices, selected = selected)
  }
  update_to_valid("selectize_migration", valid$migration)
  update_to_valid("selectize_repartition", valid$repartition)
}, ignoreInit = TRUE)

# Set up a listener for each discrete that will filter the values to the right list
lapply(names(input_discrete_vars), function(var) {
  # We don't want updates to other variables to then
  # cause an update to this variable
  # e.g observeEvent(selectize_espece, ...)
  observeEvent(input[[var]], 
               ignoreInit = ifelse(var == "selectize_espece",FALSE, TRUE), 
               #  the code is triggered for all var, but run once at init for just selectize_espece
               #  otherwise it's run several time one for all selectize...
               ignoreNULL = FALSE, {
    if (input$nav == "devalpomi") {
      
    rvdam$op_id_pere <- vector()
    ldeval <- d_filter_select_input(input,ldeval_origin = shiny_deval_list)
    # restrict dataset d
    if (is.null(ldeval)) return()
    d <- ldeval$tablemortalitydam[d_filter_index(ldeval$tablemortalitydam, input), ] 
    } else { #input$nav == "montepomi"
      
      if (is.null(result_per_dam_sp[[params()$species]])) stop(sprintf("You need to run the assessement of individual dam effect for %s,
                                                                  run Rmarkdown/individual_dam_effect.qmd for this species", params()$species))
      rerunmontepomi(rerunmontepomi() + 1) # this will cause predreact() to refresh
      #below the calculation of val_mont is triggered by the change in  predreact()
      
    }
  })
})


status <- reactiveValues(
  con = NULL,
  connectOK = FALSE
)
# this is specific to the linux server
# I put .Renviron in home/shiny 
# sudo nano /home/shiny/.Renviron
# sudo chown shiny:shiny /home/shiny/.Renviron
# sudo chmod 600 /home/shiny/.Renviron
# ls -la /home/shiny
# ----- then uncomment this on the server ----------------
# readRenviron("~/.Renviron")
# Sys.getenv("mainpass")

load_database <- function(serveur_postgres, status) {	
  # Define pool handler by pool on global level
  # Options for setting up the connexion
  if (serveur_postgres == "localhost") {
    options(
      eda.dbname = cred$dbnameeda,
      eda.host = cred$hostlocal,
      eda.password = decrypt_string(cred$passwordlocal, mainpass),
      eda.user = decrypt_string(cred$userlocal, mainpass),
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
