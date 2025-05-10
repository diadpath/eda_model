#pour tester ctrl F3
#options(shiny.reactlog = TRUE)
setwd("C:\\workspace\\eda_model\\eda_devalpomi\\shiny")
library(shiny)
library(bslib)
library(dplyr)
library(lubridate)
library(plotly)
#library(chiflights22)
library(histoslider)
library(rlang)
library(ggdark) # devtools::install_github("nsgrantham/ggdark")
source("global.R")

SLIDER_HEIGHT <- 150
options(shiny.fullstacktrace = TRUE)


# TODO generate basins
CHOICES <- list(
    espece = c(        
        "Anguille Europeenne" = "eel",
        "Saumon Atlantique" = "sat"
    ),
    bassin = c(
        "Scorff",
        "Vilaine",
        "Allier"
    ),
    migration = c(        
        "Vilaine",
        "Elorn",
        "Touques",     
        "Constant (salmo)"
    ),
    repartition = c(
        "Current",
        "Pristine",
        "Transport"
    ),
    ouvrages_potentiels =
        c("FALSE","TRUE")
)



sidebar_acc <- accordion(    
    accordion_panel(
        title = "Espece (M+D)",
        value = "acc_espece",
        icon = fontawesome::fa("fish-fins"),
        uiOutput("devalpomi_reset"),
        selectizeInput(
            "selectize_espece", "Espece",
            choices = CHOICES$espece,
            selected = CHOICES$espece[1],
            multiple = FALSE,
            options = list(plugins = "remove_button", closeAfterSelect = TRUE)
        )    
    ),
    accordion_panel(
        title = "Bassin (M)",
        value = "acc_bassin",
        icon = fontawesome::fa("water"),
        uiOutput("bassin_reset"),
        selectizeInput(
            "selectize_bassin", "Bassin",
            choices = CHOICES$bassin,
            selected = CHOICES$bassin[1],
            multiple = TRUE,
            options = list(plugins = "remove_button", closeAfterSelect = TRUE)
        )
    ),
    accordion_panel(
        title = "Migration (D)",
        value = "acc_migration",
        icon = fontawesome::fa("arrow-trend-up"),
        uiOutput("migration_reset"),
        selectizeInput(
            "selectize_migration", "Migration",
            choices = CHOICES$migration,
            selected = CHOICES$migration[1],
            multiple = FALSE,
            options = list(plugins = "remove_button", closeAfterSelect = TRUE)
        )        
    ),
    accordion_panel(   
        title = "Répartition (D)",
        value = "acc_repartition",
        icon = fontawesome::fa("truck"),
        selectizeInput(
            "selectize_repartition", "Repartition",
            choices =CHOICES$repartition, # TODO ADAPT WHEN SALMO OR EEL
            selected = CHOICES$repartition[1],
            multiple = FALSE,
            options = list(plugins = "remove_button", closeAfterSelect = TRUE)
        )   
    ),
    accordion_panel(
        title = "Données manquantes (D)",
        value = "acc_donnees",
        icon = fontawesome::fa("question"),
        selectizeInput(
                "selectize_ouvrages_potentiels", "Extrapolation",
                choices = c("oui"=CHOICES$ouvrages_potentiels[2],"non"=CHOICES$ouvrages_potentiels[1]),# FALSE TRUE 
                selected = CHOICES$ouvrages_potentiels[1],
                multiple = FALSE,
                options = list(plugins = "remove_button", closeAfterSelect = TRUE)            
            )%>% tooltip(
                bsicons::bs_icon("info-circle", title = ""),
                tooltip_ouvrages_potentiels
            )
    ),
    id = "sidebar_acc",
    open = c("Espece","Bassin")
)

card_carte_ouvrage_actu <- card(
    full_screen = TRUE,
    card_header(
        "Carte de l'effet des ouvrages",
        tooltip(
            bsicons::bs_icon("info-circle", title = "A propos du calcul"),
            "La taille des points est proportionelle au gain potentiel de
                l'enlèvement de l'ouvrage, calculé en nombre de juvéniles."
        ),
        class = "d-flex justify-content-between align-items-center"
    ),
    #plotlyOutput("flight_paths")
    leafletOutput("carte_ouvrage_actu"), # , height = "600px"  
    max_height = 400,
    min_height = 50
)


card_tableau_ouvrage_rank <- card(
    full_screen = TRUE,
    card_header(
        "Tableau de classement ouvrages",
        class = "d-flex justify-content-between align-items-center"
    ),
    max_height = 400,
    min_height = 50,
    div(DT::DTOutput("tableau_ouvrage_rank"), style = "font-size:80%") # sinon caractères trop gros
)

card_carte_ouvrage_select <- card(
    full_screen = TRUE,
    card_header(
        "Selection des ouvrages",
        tooltip(
            bsicons::bs_icon("info-circle", title = "Instructions pour la sélection"),
            "blablabla"
        ),
        class = "d-flex justify-content-between align-items-center"
    ),
    leafletOutput("carte_ouvrage_select"), # , height = "600px"  
    max_height = 400,
    min_height = 50)
card_tableau_ouvrage_select <- card(
    full_screen = TRUE,
    card_header(
        "Tableau de modification des ouvrages",
        class = "d-flex justify-content-between align-items-center"
    ),
    max_height = 400,
    min_height = 50,
    div(dataTableOutput("tableau_ouvrage_select"), style = "font-size:80%") # sinon caractères trop gros
)
card_carte_bassin_gain <- card(
    full_screen = TRUE,
    card_header(
        "Gain de production",
        tooltip(
            bsicons::bs_icon("info-circle", title = "A propos du calcul"),
            "blabla todo"
        ),
        class = "d-flex justify-content-between align-items-center"
    ),
    #plotlyOutput("flight_paths")
    leafletOutput("carte_bassin_gain"), # , height = "600px"  
    max_height = 400,
    min_height = 50)
card_graphique_gain <- card(
    full_screen = TRUE,
    card_header(
        "Diagramme du gain de production",
        tooltip(
            bsicons::bs_icon("info-circle", title = "A propos du calcul"),
            "blabla todo"
        ),
        class = "d-flex justify-content-between align-items-center"
    ),
    plotlyOutput("plotly_gain"),
    max_height = 400,
    min_height = 50)

# --------------------------- UI ----------------------------------------------------------

ui <- page_navbar(
    fillable = TRUE,
    fillable_mobile = TRUE,
    id = "nav",
    theme = bs_theme(
        preset = "shiny",
        primary = PRIMARY,
        secondary=SECONDARY,
        success = SUCCESS,
        warning = WARNING,
        danger = DANGER, 
        font_scale = 0.8,
        base_font = c("Grandstander", "sans-serif"),
        code_font = c("Courier", "monospace"),
        heading_font = "'Helvetica Neue', Helvetica, sans-serif"
#        base_font = font_google("Fira Sans"),
#        code_font = font_google("Fira Code"),
#        heading_font = font_google("Fredoka One")
    ),
    lang = "en",    
    title = tags$span(
        tags$img(
            src = "hexdevalpomi.svg",
            width = "46px",
            height = "auto",
            class = "me-3",
            alt = "Shiny hex logo"
        ),
        "MONTEPOMI - DEVALPOMI"
    ),
    #tags$head(tags$style(HTML('.bslib-value-box  .value-box-value {font-size:18px;}'))), #.value-box-title {font-size:16px;}
    sidebar = sidebar(width = 275, sidebar_acc),
    nav_spacer(),
    nav_panel(
        "devalpomi",
    ),
    nav_panel(
        "montepomi",
        tabsetPanel(
            id = "tabsetpanel_montepomi",
            type= "pills",
            tabPanel("Situation actuelle",
                accordion( 
                    id = "accordion_situation_actuelle",
                    open = c("Résumé","Résultats"),
                    accordion_panel(
                        "Résumé",
                        #value = "accordion_panel_resume",
                        uiOutput("value_boxes_montepomi"),
                        open=TRUE),
                    accordion_panel(
                        "Résultats",
                        #value = "accordion_panel_bassin",
                        layout_columns(
                            card_carte_ouvrage_actu, card_tableau_ouvrage_rank
                        ),
                        open=TRUE))     
            ),
            tabPanel("Scenarios",
                layout_columns(
                    card_carte_ouvrage_select, card_tableau_ouvrage_select
                ),
                layout_columns(
                    card_carte_bassin_gain, card_graphique_gain)),
            tabPanel("Rapport",   
                layout_columns(              
                    card(
                        selectizeInput(
                                "selectize_choix_scenario", "Choix des scenarios",
                                choices = "test.csv",# FALSE TRUE 
                                selected = NULL,
                                multiple = TRUE,
                                options = list(plugins = "remove_button", closeAfterSelect = TRUE)            
                            )%>% tooltip(
                                bsicons::bs_icon("info-circle", title = "Scénario"),
                                tooltip_selectize_choix_scenario  
                            )),
                    card(
                        selectizeInput(
                            inputId ="selectize_choix_scenario_reference", 
                            label = "Choix du scénario de référence",
                            choices = "current",
                            selected = "current",
                            multiple = TRUE,
                            options = list(plugins = "clear_button", closeAfterSelect = TRUE))
                         )%>% tooltip(
                             bsicons::bs_icon("info-circle", title = "Scénario référence"),
                             tooltip_selectize_scenario_ref 
                         )),                
                layout_sidebar(fillable=TRUE,
                    sidebar = sidebar(
                        actionButton("bouton_rapport", label ="Editer rapport"))),
            )              
        )),
    nav_item(
        input_dark_mode(id = "dark_mode", mode = "light")
    ),
    selected ="montepomi"
)


server <- function(input, output, session) {
  
  # observer if montepomi or devalpomi tabs are open to close the
  # accordions accordingly
  observeEvent(input$nav,{
        if (input$nav == "montepomi") {
          accordion_panel_open(id= "sidebar_acc", c("acc_espece", "acc_bassin"), session = session)
          accordion_panel_close(id = "sidebar_acc", values=c("acc_migration","acc_repartition","acc_donnees"), session = session)
        } else if (input$nav == "devalpomi"){
          accordion_panel_close(id = "sidebar_acc", values="acc_bassin", session = session)
          accordion_panel_open(id = "sidebar_acc", values=c("acc_espece","acc_migration","acc_repartition","acc_donnees"), 
              session = session)
        }
      },ignoreInit = TRUE)
  # observe click on the button, then scenario changes from current to the list of values
  # on the drive.
  observeEvent(input$check_box_choix_ref,{
        if (!input$check_box_choix_ref) {         
                     updateSelectizeInput(session,
                      "selectize_choix_scenario_reference", 
                      choices = c("current","test1.csv","test2.csv"),
                      selected = "current")
         }
      })
  
  output$value_boxes_montepomi <- renderUI({
        # TODO calculate values dynamically
        vals <- list(
            "surface_actuelle"="1000ha",
            "surface_pristine" = "20000ha",
            "pourcent_surface"="26%",
            "Njuv_actuel"= 10000,
            "Njuv_pristine"= 20000,
            "pourcent_juv"="50%",
            "pourcent_passe"="2%")
        box_surface <- value_box(
                title = "POURCENTAGE SURFACE ACCESSIBLE",
                value =  vals$pourcent_surface, 
                full_screen = FALSE,
                showcase = bsicons::bs_icon("water"),#               
                fill = TRUE
            ) %>% 
            tooltip(bsicons::bs_icon("info-circle", title = "Surface accessible"),
                "Sans ouvrages :",
                vals$surface_pristine,
                "Actuelle :",
                vals$surface_actuelle)       
        
        box_production <- value_box(
                title = "POURCENTAGE PRODUCTION JUVENILES",
                value=vals$pourcent_juv,
                tags$p("toto"),
                showcase = bsicons::bs_icon("file-earmark-bar-graph-fill"),
                fill = TRUE #,
            #theme = "bg-gradient-teal-blue"         
            ) %>% 
            tooltip(bsicons::bs_icon("info-circle", title = "Production de juvéniles"),
                "Actuelle :",    
                vals$Njuv_actuel,
                "Pristine: ",
                vals$Njuv_pristine)             
        
        box_passe <- value_box(
            title="POURCENTAGE OUVRAGES AVEC PASSE",
            value =vals$pourcent_passe,        
            showcase = bsicons::bs_icon("bookshelf"),
            fill = TRUE #,
        #theme = "bg-gradient-teal-orange"  
        )             
        
        layout_columns(class = "mb-0", box_surface, box_production, box_passe) #       
      })
  
  
  
}

shinyApp(ui = ui, server = server)


