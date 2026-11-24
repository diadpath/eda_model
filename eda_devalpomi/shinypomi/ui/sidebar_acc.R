
# migration and repartition start on a valid combination for the default
# species, they are then updated when the species changes (server_both1.R, #93)
deval_default <- DEVAL_CHOICES[[CHOICES$espece[1]]]

sidebar_acc <- accordion(
  accordion_panel(
    title = "Espece (M+D)",
    value = "acc_espece",
    icon = fontawesome::fa("fish-fins"),
    #uiOutput("devalpomi_reset"),
    selectizeInput(
      "selectize_espece", "Espece",
      choices = CHOICES$espece,
      selected = CHOICES$espece[1],
      multiple = FALSE,
      options = list(plugins = "remove_button", closeAfterSelect = TRUE)
    )    
  ),
  accordion_panel(
    title = "Bassin (M+D)",
    value = "acc_bassin",
    icon = fontawesome::fa("water"),
    #uiOutput("bassin_reset"),
    # grands ensembles (devalpomi, and the Loire in montepomi) and sub basins (#96)
    selectizeInput(
      "selectize_bassin", "Bassin",
      choices = CHOICES$bassin,
      selected = CHOICES$bassin[[1]],
      multiple = TRUE,
      options = list(plugins = "remove_button", closeAfterSelect = TRUE)
    )
  ),
  accordion_panel(
    title = "Migration (D)",
    value = "acc_migration",
    icon = fontawesome::fa("arrow-trend-up"),
    #uiOutput("migration_reset"),
    selectizeInput(
      "selectize_migration", "Migration",
      choices = deval_default$migration,
      selected = deval_default$migration[1],
      multiple = FALSE,
      options = list(plugins = "remove_button", closeAfterSelect = TRUE)
    )        
  ),
  accordion_panel(   
    title = span("Répartition (M+D)",
                 tooltip(
                   bsicons::bs_icon("info-circle", title = "Répartition"),
                   tooltip_repartition,
                   options = list(
                     customClass = "wide-tooltip"
                   )
                 )
    ),
    value = "acc_repartition",
    icon = fontawesome::fa("truck"),
    selectizeInput(
      "selectize_repartition", "Repartition",
      choices = deval_default$repartition,
      selected = "Pristine",
      multiple = FALSE,
      options = list(plugins = "remove_button", closeAfterSelect = TRUE)
    ) 
  ),
  accordion_panel(
    title = span("Données manquantes (D)",
                 tooltip(
                   bsicons::bs_icon("info-circle", title = "Données manquantes"),
                   tooltip_ouvrages_potentiels
                 )
    ),
    value = "acc_donnees",
    icon = fontawesome::fa("question"),
    selectizeInput(
      "selectize_ouvrages_potentiels", "Extrapolation",
      choices = c("oui" = CHOICES$ouvrages_potentiels[2],
                  "non" = CHOICES$ouvrages_potentiels[1]),# FALSE TRUE 
      selected = CHOICES$ouvrages_potentiels[1],
      multiple = FALSE,
      options = list(plugins = "remove_button", closeAfterSelect = TRUE)            
    )
  ),
  accordion_panel(
    title = "Connexion",
    value = "acc_connect",
    icon = fontawesome::fa("network-wired"),
    textOutput(outputId = "text_output_dbconnexion" ) 
  ),
  id = "sidebar_acc",
  open = c("Espece","Bassin","Connexion")
)
