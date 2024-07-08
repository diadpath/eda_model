#pour tester ctrl F3
options(shiny.reactlog = TRUE)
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


CHOICES <- list(
    espece = c(        
        "Anguille Europeenne" = "eel",
        "Saumon Atlantique" = "sat"
    ),
    secteur = c(
        "Loire-Bretagne"
    ),
    migration = c(        
        "Vilaine",
        "Elorn",
        "Touques",     
        "Constant (salmo)"
    #TODO adapt select to taxa
    ),
    repartition = c(
        "Current",
        "Pristine",
        "Transport"
    ),
    ouvrages_potentiels =
        c("FALSE","TRUE")#,
    #carte = c("mapview (rapide)", "leaflet (plus lent)")
)

# Create dataset to initialise the values in slider
ouvrages <- filter_select_input(input =list(
        selectize_espece = CHOICES[["espece"]][1],
        selectize_secteur = CHOICES[["secteur"]][1],
        selectize_repartition = CHOICES[["repartition"]][1],
        selectize_migration = CHOICES[["migration"]][1],
        selectize_ouvrages_potentiels = CHOICES[["ouvrages_potentiels"]][1]),
    ldeval_origin = shiny_deval_list)$tablemortalitydam

sidebar_acc <- accordion(
    open = c("Espece","Secteur"),
    accordion_panel(
        "Espece",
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
        "Secteur",
        icon = fontawesome::fa("earth-europe"),
        uiOutput("secteur_reset"),
        selectizeInput(
            "selectize_secteur", "Secteur",
            choices = CHOICES$secteur,
            selected = CHOICES$secteur[1],
            multiple = FALSE,
            options = list(plugins = "remove_button", closeAfterSelect = TRUE)
        )  
    ),
    accordion_panel(
        "Migration",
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
        "Répartition",
        icon = fontawesome::fa("truck"),
        selectizeInput(
            "selectize_repartition", "Migration",
            choices =CHOICES$repartition, # TODO ADAPT WHEN SALMO OR EEL
            selected = CHOICES$repartition[1],
            multiple = FALSE,
            options = list(plugins = "remove_button", closeAfterSelect = TRUE)
        )   
    ),
    accordion_panel(
        "Données manquantes",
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
    accordion_panel(
        "Filtres",
        icon = fontawesome::fa("sliders"),
        input_histoslider(
            "distanceseam", "Distance mer",
            ouvrages$distanceseam,  #
            height = SLIDER_HEIGHT,
            options = list(handleLabelFormat = "0d")
        ),
        # TODO conditional panel eel sat (use prod_mod_actu for salmon)
        input_histoslider(
            "nsilver", "Production en amont",
            ouvrages$nsilver,
            height = SLIDER_HEIGHT,
            options = list(handleLabelFormat = "0d")
        ),
        
        input_histoslider(
            "net_nb_killed", "Net nb killed",
            ouvrages$net_nb_killed,
            height = SLIDER_HEIGHT,
            options = list(handleLabelFormat = "0d")
        )
     )#,
    # accordion_panel(
    #   "Cartes",
    #   icon = fontawesome::fa("map"),
    #   radioButtons(inputId = "radiobutton_map",
    #                label = "Choix carte",
    #                choices = CHOICES$carte,
    #                selected = CHOICES$carte[1]
    #                )
    #   )
    
)

card_migration <- card(
    full_screen = TRUE,
    card_header(
        "Migration en fonction du débit",
        tooltip(
            bsicons::bs_icon("info-circle", title = "A quels débits se font les migrations ?"),
            "Hypothèses concernant les débits de dévalaison, ajuster à l'aide de l'onglet migration dans le menu à gauche"
        ),
        class = "d-flex justify-content-between align-items-center"
    ),
    plotlyOutput("plotlyeelmig"),
    max_height = 400,
    min_height = 50)

card_carte_mortalite <- card(
    full_screen = TRUE,
    card_header(
        "Carte des mortalités",
        tooltip(
            bsicons::bs_icon("info-circle", title = "A propos des mortalités"),
            "La taille des points est proportionelle à la mortalité TODO"
        ),
        class = "d-flex justify-content-between align-items-center"
    ),
    #plotlyOutput("flight_paths")
    leafletOutput("carte_mortalite"), # , height = "600px"  
    max_height = 400,
    min_height = 50
)

card_tableau_mortalite_ouvrage <- card(
    full_screen = TRUE,
    card_header(
        "Mortalité par ouvrage",
        # TODO check si besoin d'un popover, si besoin ajouter un bindcache sur 
#        popover(
#            bsicons::bs_icon("gear", title = "Settings"),#            
#            radioButtons(
#                "source", "Source données",
#                c("ROE", "ICE"),
#                inline = TRUE
#            )
#        ),
        class = "d-flex justify-content-between align-items-center"
    ),
    max_height = 400,
    min_height = 50,
    div(dataTableOutput("tableau_mortalite_ouvrage"), style = "font-size:80%") # sinon caractères trop gros
)

navset_card_mortalite_ouvrage <- navset_card_underline(
    title = "Mortalité à l'ouvrage",
    full_screen = TRUE,
    id = "navset_card_ouvrage",
    sidebar = sidebar(
        position = "right",
        width = "50%",        
        open = TRUE,      
        conditionalPanel(
            "input.navset_card_ouvrage === 'Debits'",
            card(uiOutput('stationhydroreference'), 
                max_height = 400, 
                min_height = 50) # as_fill_carrier add a fill property to a tab
        ),
        conditionalPanel(
            "input.navset_card_ouvrage === 'Taux de mortalité'",
            card(
                div(dataTableOutput("turbinetable"), style = "font-size:80%"),
                div(dataTableOutput("calculationcodetable"), style = "font-size:80%"),           # 
                max_height = 400, 
                min_height = 50)
        ),
        conditionalPanel(
            "input.navset_card_ouvrage === 'Population' && input.selectize_espece === 'eel'",
            card(plotlyOutput('plotlysexeel'), 
                max_height = 400, 
                min_height = 50)
        ),
        conditionalPanel(
            "input.navset_card_ouvrage === 'Ouvrage'",
            card(uiOutput("htmltrashrack"), 
                max_height = 400, 
                min_height = 50)        
        )
    ),
    nav_panel(
        "Debits",
        card(plotlyOutput('plotlyflow'), 
            tooltip(bsicons::bs_icon("info-circle", title = "A propos des débits"),
                "Proportion du débit passant au niveau des déversoirs de l'ouvrage et dans les turbines pour chaque débit classé."),
            max_height = 400, 
            min_height = 50)            
    ),
    nav_panel(
        "Taux de mortalité",
        card(plotlyOutput("plotlyquantileflowmortality"),
            tooltip(bsicons::bs_icon("info-circle", title = "A propos des mortalités par débit classés"),
                "Taux de mortalité à l'ouvrage en fonction des débits classés."),
            max_height = 400, 
            min_height = 50)
    
    ),
    # TODO test if conditional panel works there
    nav_panel(
        "Population",
        #titlePanel("Population"),
        #condition = "input.selectize_espece === 'eel'",        
        card(plotlyOutput("plotlysizeeel"),        
            tooltip(bsicons::bs_icon("info-circle", title = "A propos des données de migration"),
                "Structure en taille des migrants."),
            max_height = 400, 
            min_height = 50)
    ),
    nav_panel(
        "Ouvrage",
        card(
            uiOutput("htmldam"),
            max_height = 400, 
            min_height = 50)
    ) 


# TODO voir comment ça s'agence ....    
)

# --------------------------- UI ----------------------------------------------------------

ui <- page_navbar(
    fillable = TRUE,
    fillable_mobile = TRUE,    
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
            src = "hex-Devalpomi.png",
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
        accordion(  
            open = c("Résumé","Bassin"),
            accordion_panel(
                "Résumé",
                uiOutput("value_boxes"),
                open=TRUE),
            accordion_panel(
                "Bassin",
                layout_columns(
                    card_carte_mortalite, card_tableau_mortalite_ouvrage
                ),
                open=TRUE),
            accordion_panel(
                "ouvrage",
                layout_columns(card_migration,navset_card_mortalite_ouvrage,col_widths=c(4,8)),
                open =FALSE
            ))),
    nav_panel(
        "montepomi",
        card(
            card_header("MONTEPOMI"),            
            DT::dataTableOutput("table_montepomi")
        )
    ),
    nav_item(
        input_dark_mode(id = "dark_mode", mode = "light")
    )
)


# --------------------------- SERVER ----------------------------------------------------------

server <- function(input, output, session) {
  # ---------------------------------------------------------
  # Flights tab logic
  #
  # ---------------------------------------------------------
  
  # Mapping from input id name to updating input function
  input_discrete_vars <- list(
      selectize_espece = updateSelectInput,
      selectize_secteur = updateSelectInput,
      selectize_migration = updateSelectInput,
      selectize_repartition = updateSelectInput,
      selectize_ouvrages_potentiels = updateSelectInput
  )
  input_numeric_vars <- list(
      histoslider_distance_sea = update_histoslider,
      histoslider_prod_amont = update_histoslider,
      histoslider_taux_mortalite_ouvrage = update_histoslider
  )
  
  observeEvent(input$selectize_espece, ignoreInit = TRUE, ignoreNULL = FALSE, {
        if (input$selectize_espece == "sat")
          updateSelectInput(inputId="selectize_migration", selected ="Constant (salmo)")
       if (input$selectize_espece == "eel" & input$selectize_migration == "Constant (salmo)")
      updateSelectInput(inputId="selectize_migration", selected ="Vilaine")
      })
  
  # Set up a listener for each discrete that will filter the values to the right list
  # and update the sliders with update_histoslider
  lapply(names(input_discrete_vars), function(var) {
        # We don't want updates to other variables to then
        # cause an update to this variable
        do_update <- reactiveVal(TRUE)
        # e.g observeEvent(selectize_espece, ...)
        observeEvent(input[[var]], ignoreInit = TRUE, ignoreNULL = FALSE, {
              if (input$selectize_espece=="sat" & input$selectize_migration != "Constant (salmo)") return()
              if (!do_update()) return()
              do_update(FALSE)
              on.exit(do_update(TRUE), add = TRUE) 
              rvdam$op_id_pere <- vector()
              ldeval <- filter_select_input(input,ldeval_origin = shiny_deval_list)
              # restrict dataset d
              d <- ldeval$tablemortalitydam[filter_index(ldeval$tablemortalitydam, input), ]
              
              if (nrow(d) == 0) return()
              
              # change all sliders values and histogram according to new data
              lapply(names(input_numeric_vars), function(v) {
                    
                    input_val <- input[[v]] # valeur dans le slider = un vecteur de deux éléments
                    update_input_func <- input_numeric_vars[[v]] # parce que input_vars c'est des fonctions e.g. update_histoslider(v=histoslider_distanceseam)
                    # applique la fonction update_histoslider_var (var = distanceseam....)
                    update_input_func(
                        id = v,
                        values = d[[v]],
                        start = input_val[1],
                        end = input_val[2]
                    )                  
                  })
            })
      })
  
# create observeEvent for numerid variables (sliders) that will update other sliders accordingly
  lapply(names(input_numeric_vars), function(var) {
        # We don't want updates to other variables to then
        # cause an update to this variable
        do_update <- reactiveVal(TRUE)
        
        observeEvent(input[[var]], ignoreInit = TRUE, ignoreNULL = FALSE, {
              if (input$selectize_espece=="sat" & input$selectize_migration != "Constant (salmo)") return()
              if (!do_update()) return()
              do_update(FALSE)
              on.exit(do_update(TRUE), add = TRUE)
              
              ldeval <- filter_select_input(input,ldeval_origin = shiny_deval_list)
              d <- ldeval$tablemortalitydam[filter_index(ldeval$tablemortalitydam, input), ]
              
              if (nrow(d) == 0) return()
              # this will select the variables (siders) which were not selected already
              other_vars <- setdiff(names(input_numeric_vars), var)
              lapply(other_vars, function(v) {
                    
                    input_val <- input[[v]]
                    update_input_func <- input_numeric_vars[[v]] 
                    # 
                    update_input_func(
                        id = v,
                        values = d[[v]],
                        start = input_val[1],
                        end = input_val[2]
                    )                    
                  })
            })
      })
  
  
  output$devalpomi_reset <- renderUI({
        req(c(input$selectize_espece, input$selectize_secteur, input$selectize_migration))
        # c'est le truc bleu qui s'affiche (actionLink est surveillé par un observeEvent)
        actionLink(
            "devalpomi_reset", "Réinitialise",
            style = htmltools::css(
                position = "absolute",
                right = "1rem",
                text_decoration = "none",
                font_weight = 700,
                font_size = ".875rem"
            )
        )
      })
  
  observeEvent(input$devalpomi_reset, {
        updateSelectInput(
            inputId = "selectize_espece",
            choices = CHOICES$espece
        )
        updateSelectInput(
            inputId = "selectize_secteur",
            choices = CHOICES$secteur
        )
        updateSelectInput(
            inputId = "selectize_migration",
            choices = CHOICES$migration
        )
        updateSelectInput(
            inputId = "selectize_repartition",
            choices = CHOICES$repartition
        )
        updateSelectInput(
            inputId = "selectize_ouvrage_potentiel",
            choices = CHOICES$ouvrage_potentiel
        )
      })
  
  # Load data corresponding to selection
  
  list_deval <- reactive({
        if (input$selectize_espece=="sat" ) {
          validate(need(input$selectize_espece=="sat" & input$selectize_migration == "Constant (salmo)", 
                  message = "wait"))
        }
        ldeval <- filter_select_input(input,ldeval_origin = shiny_deval_list)
        # restrict dataset according to histosilders
    # TODO
        #ldeval$tablemortalitydam <- ldeval$tablemortalitydam[filter_index(ldeval$tablemortalitydam, names(input_numeric_vars)), ]
        validate(need(!is.null(ldeval), message = "combinaison impossible"))
        ldeval
        
      })  
  
  list_deval_layer <- reactive({
       
        if (input$selectize_espece=="sat" ) {
          validate(need(input$selectize_espece=="sat" & input$selectize_migration == "Constant (salmo)", 
                  message = "wait"))
        }
    if (input$selectize_espece=="eel" ) {
      validate(need(input$selectize_espece=="eel" & (input$selectize_migration == "Vilaine" |
                                                       input$selectize_migration == "Elorn"  |
                                                       input$selectize_migration == "Touques") , 
                    message = "wait"))
    }
        ldevallayer <- get_mortouvrage_layer(
            ldeval_origin = shiny_deval_list,
            espece. = input$selectize_espece,
            basin. = input$selectize_secteur,
            repartition. = input$selectize_repartition,
            migration. = input$selectize_migration,
            model_missing.=input$selectize_ouvrages_potentiels)
        ldevallayer$mortouvrage_layer <- ldevallayer$mortouvrage_layer[filter_index(ldevallayer$mortouvrage_layer, input), ]
        ldevallayer
      }) 
  
  summary_vals <- reactive({   
        summarize_devalpomi(list_deval(),species=input$selectize_espece)
      })
  
  output$value_boxes <- renderUI({
        vals <- summary_vals() # a list
        box_mortalite_bassin <- value_box(
                title = "MORTALITE BASSIN",
                value = withMathJax(paste0("$$N\\dagger",format(vals$"Ndagger(sumnbmort)", big.mark = "~"),"$$")),
                tags$p(paste0(switch(input$selectize_espece,"eel"="Anguilles argentées ","sat"="Smolts "), switch(input$selectize_espece,"eel"="mortes","sat"="morts"))),
                full_screen = FALSE,
                showcase = bsicons::bs_icon("sign-intersection-y"),
#                showcase = plot_ly(data = list_deval()$data, x=~mort_rate, type="histogram",color = I("white"), span = I(1),
#                         alpha = 0.2)%>%
#                    config(displayModeBar = F) %>%
#                    htmlwidgets::onRender(
#                        "function(el) {
#                            var ro = new ResizeObserver(function() {
#                            var visible = el.offsetHeight > 200;
#                            Plotly.relayout(el, {'xaxis.visible': visible});
#                            });
#                            ro.observe(el);
#                            }"
#                      ),
                #theme = "bg-gradient-yellow-teal",
                fill = TRUE
            ) %>% 
            tooltip(bsicons::bs_icon("info-circle", title = "Pourcentage mortalite du bassin"),
                "Pourcentage de mortalité du bassin",
                withMathJax(paste("$$T\\dagger~",vals$T_dagger,"$$")))
        
        
        box_mortalite_ouvrage <- value_box(
                title = withMathJax("TAUX MORTALITE MOYEN"),
                value=withMathJax(paste("$$\\tau~", vals$mean_tau,"$$")),
                tags$p("Au droit des ouvrages"),
                showcase = bsicons::bs_icon("hypnotize"),
                fill = TRUE #,
            #theme = "bg-gradient-teal-blue"         
            ) %>% 
            tooltip(bsicons::bs_icon("info-circle", title = "Taux de mortalite moyen"),
                "Taux de mortalité moyen \n",
                "Sur les parcours aval :",
                #withMathJax(sprintf("$$\\text{Parcours aval }\\bar{\\tau_{\\zeta}}~%s$$",vals$mean_tau_zetta)),
				withMathJax(sprintf("$$\\bar{\\tau_{\\zeta}}~%s$$",vals$mean_tau_zetta)),
                "En amont des premiers ouvrages : ",
                withMathJax(sprintf("$$\\bar{\\tau_{\\zeta_{up}}}~%s $$", vals$mean_tau_zetta_up)))             
        
        box_production <- value_box(
                title="PRODUCTION DU BASSIN",
                value =withMathJax(paste0("$$N~",format(vals$N, big.mark = "~"),"$$")),
                tags$p(switch(input$selectize_espece,"eel"="Anguilles argentées ","sat"="Smolts ")),        
                showcase = bsicons::bs_icon("water"),
                fill = TRUE #,
            #theme = "bg-gradient-teal-orange"  
            ) %>% 
            tooltip(bsicons::bs_icon("info-circle", title = "Production aval"),
                sprintf("Avec %.0f%% produits en aval des premiers ouvrages",vals$Ndown))        
        layout_columns(class = "mb-0", box_mortalite_bassin, box_mortalite_ouvrage, box_production) #
      }) #%>%
# here list_deval will always be the same, there is no side effect of using summary_vals() so this avoid unnecessary computation
  #bindCache(list_deval(), input$dark_mode)
  
  output$plotlyeelmig <- renderPlotly({
        req(input$selectize_migration)
        g <- ggplot(mf, aes(Q, Percentage, fill=loc)) +
            geom_line(aes(color = loc)) + 
            geom_point(aes(color=loc)) +
            geom_col( alpha=0.5, data= subset(mf, loc==input$selectize_migration), show.legend =FALSE)+
            scale_colour_manual(values=c(I(PRIMARY),I(SECONDARY),I(DANGER),I(WARNING)))+
            scale_fill_manual(values=c(I(PRIMARY),I(SECONDARY),I(DANGER),I(WARNING))) 
        if (input$dark_mode=="light") g <- g + theme_light() else g <- g+ dark_theme_gray()
        plotly_base(g, ggplot=TRUE, dark_mode=input$dark_mode)
      })
  
  
  output$carte_mortalite <- renderLeaflet({
        shinybusy::show_modal_spinner(spin="flower", text="loading map")
        m <- m_map(
            ldeval_layer=list_deval_layer(),
            dark_mode = input$dark_mode)@map
        shinybusy::remove_modal_spinner() 
        m
      }) #%>%
  # bindCache(list_deval_layer(), input$dark_mode)
  
  # reactive part on leaflet 
  
  ## reactive values for dam rvdam
  rvdam <-reactiveValues()
  rvdam$op_id_pere <- vector()
  
  observeEvent(input$tableau_mortalite_ouvrage_rows_selected, { 	
        mortouvrage_layer <- list_deval_layer()$mortouvrage_layer
        
        mortouvrage_layer <- mortouvrage_layer  %>%	
            filter(!is.na(mort_rate)) %>%
            arrange(desc(potential_nb_killed)) 
        # test : row_selected <- mortouvrage_layer[1,]
        row_selected <- mortouvrage_layer[input$tableau_mortalite_ouvrage_rows_selected,]
        
        proxy <- leafletProxy('carte_mortalite')
        if (! is.null(rvdam$op_id_pere)){
          # a dam was already selected 
          proxy %>% removeMarker(layerId = "pulsemarkerlayer") %>% 									       
              addPulseMarkers( lng = st_coordinates(row_selected)[1], 
                  lat = st_coordinates(row_selected)[2], 
                  layerId = "pulsemarkerlayer",          
                  icon = makePulseIcon(color = "limegreen",
                      iconSize =  10, 
                      animate = TRUE, 
                      heartbeat = 3))						
        } else {				
          
          proxy %>%  									       
              addPulseMarkers( lng = st_coordinates(row_selected)[1], 
                  lat = st_coordinates(row_selected)[2], 
                  layerId = "pulsemarkerlayer",          
                  icon = makePulseIcon(color = "limegreen",
                      iconSize =  10, 
                      animate = TRUE, 
                      heartbeat = 3))			}
        # finally set the reactive value
        rvdam$op_id_pere <- row_selected$op_id       
      }) # no bindCache for an observer
  
  observeEvent(input$carte_mortalite_marker_click,  {			
        
        # set the id in reactive value -------------------------
        rvdam$op_id_pere <- input$carte_mortalite_marker_click$id	
        
        mortouvrage_layer <- list_deval_layer()$mortouvrage_layer
        
        mortouvrage_layer <- mortouvrage_layer  %>%	
            
            filter(!is.na(mort_rate)) %>%
            arrange(desc(potential_nb_killed)) 
        # test : row_selected <- mortouvrage_layer[1,]
        row_selected <- mortouvrage_layer[mortouvrage_layer$op_id==rvdam$op_id_pere,]
        
        # this is the same process as for datatable, remove and add marker
        proxy <- leafletProxy('carte_mortalite')
        if (! is.null(rvdam$op_id_pere)){
          # a dam was already selected 
          proxy %>% removeMarker(layerId = "pulsemarkerlayer") %>% 									       
              addPulseMarkers( lng = st_coordinates(row_selected)[1], 
                  lat = st_coordinates(row_selected)[2], 
                  layerId = "pulsemarkerlayer",          
                  icon = makePulseIcon(color = "limegreen",
                      iconSize =  10, 
                      animate = TRUE, 
                      heartbeat = 1))						
        } else {				
          
          proxy %>%  									       
              addPulseMarkers( lng = st_coordinates(row_selected)[1], 
                  lat = st_coordinates(row_selected)[2], 
                  layerId = "pulsemarkerlayer",          
                  icon = makePulseIcon(color = "limegreen",
                      iconSize =  10, 
                      animate = TRUE, 
                      heartbeat = 1))			}
        
      }) 
  
  
  
  observe (output$tableau_mortalite_ouvrage <- renderDT({
            shinybusy::show_modal_spinner(spin="flower", text="loading table")
            if (length(rvdam$op_id_pere)==0){							
              dt <- fun_tableau_mortalite_ouvrage(ldeval_layer = list_deval_layer(), 
                  selected_dam=NULL,
                  espece = input$selectize_espece,
                  basin = input$selectize_basin,
                  repartition = input$selectize_repartition,
                  migration = input$selectize_migration,
                  model_missing = input$selectize_ouvrage_potentiel)
            } else {
              dt <-fun_tableau_mortalite_ouvrage(ldeval_layer=list_deval_layer(), 
                  selected_dam=rvdam$op_id_pere,
                  espece = input$selectize_espece,
                  basin = input$selectize_basin,
                  repartition = input$selectize_repartition,
                  migration = input$selectize_migration,
                  model_missing = input$selectize_ouvrage_potentiel)							
            }
            shinybusy::remove_modal_spinner() 
            return(dt)						
          })			 
  
  ) #%>% bindCache(list_deval_layer(), input$dark_mode)
  
  output$plotlyflow <- renderPlotly({   
        #browser()
        validate(need(length(rvdam$op_id_pere)>0, "click on a dam"))
        funplotly_flow(input = input,
            ldeval = list_deval(),
            ldeval_origin=shiny_deval_list,
            op_id. = rvdam$op_id_pere,             
            dark_mode=input$dark_mode)          
      }) #%>%    bindCache(list_deval(), input$dark_mode, rvdam)
  
  output$plotlyquantileflowmortality <- renderPlotly({
        validate(need(length(rvdam$op_id_pere)>0, "click on a dam"))
        funplotly_flowmortality(ldeval = list_deval(), 
            op_id.= rvdam$op_id_pere, 
            migration. = input$selectize_migration, 
            espece. = input$selectize_espece,
            dark_mode=input$dark_mode,
            mf=mf)
      })# %>%   bindCache(list_deval(), input$dark_mode, rvdam)
  
  
  output$plotlysizeeel <- renderPlotly({
        validate(need(length(rvdam$op_id_pere)>0, "click on a dam"))
        funplotly_sizeeel(input, 
            ldeval_origin = shiny_deval_list,
            op_id. = rvdam$op_id_pere,
            dark_mode=input$dark_mode)
        # check because this function returns a ggplot
      }) #%>%  bindCache(input$dark_mode, rvdam) 
  
  output$plotlysexeel <- renderPlotly({
        validate(need(length(rvdam$op_id_pere)>0, "click on a dam"))
        funplotly_sexeel(input,
            ldeval_origin=shiny_deval_list, 
            op_id.=rvdam$op_id_pere,
            dark_mode=input$dark_mode)
        # check because this function returns a ggplot
      }) #%>%   bindCache(input$dark_mode, rvdam) 
  
  
  output$calculationcodetable <-  renderDT({
        dark_mode=input$dark_mode # to trigger change in color
        DT::datatable(calculation_code_table, rownames=FALSE,
            extensions = 'AutoFill')
      })
  
  output$turbinetable <- renderDT({
        validate(need(length(rvdam$op_id_pere)>0, "click on a dam"))
        turbinetable(ldeval=list_deval(), selected_dam=rvdam$op_id_pere)
      })   ####%>%bindCache(list_deval())  # Cannot call `bindCache()` on this object because it is marked as not cacheable.
  
  output$stationhydroreference <-  renderUI({
        validate(need(length(rvdam$op_id_pere)>0, "click on a dam"))
        tt <- getdamorigin(input, ldeval_origin=shiny_deval_list, op_id.=rvdam$op_id_pere)
        fluidPage(
            div("Flow extrapolation", style = paste("color:",I(PRIMARY),";font-size: 28px;"), align = "center"), 
            br(),
            HTML(
                paste(	
                    "<div style = 'background-color: ",switch(input$dark_mode, "light" = "#e5e5e5","dark"="#1a1a1a"), "; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
                    paste("<p align='left'><li>", "Hydro station reference : <strong>",tt$code_hydro_station,"</strong></li><br>",
                        "<li>","at idsegment<strong>", tt$station_idsegment, "</strong></li><br>",
                        "<li>","The value has been extrapolated to idsegment<strong>", tt$idsegment, "</strong></li><br>",
                        "<li>","using",  tt$idsegment_source_flow ,"as flow source :<strong>",tt$idsegment_q50, "</strong></li><br>",
                        #"Corresponding to a basin surface of ", tt$idsegment_surfacebvm2/10^6, " millions m2 "<br>",
                        "<li>","The station Q50 (October to April) is <strong>",tt$station_q50,"m<sup>3</sup>/s</strong></li><br>",			
                        "<li>","The extrapolated Q50 for the idsegment is <strong>" ,round(tt$segment_q_1004_50,2),"m<sup>3</sup>/s</strong></li></p>",
                        "</div>")
                )
            )
        )
      }) #%>%
  #bindCache(list_deval(), rvdam) 
  
  
  output$htmltrashrack <- renderUI({              
        validate(need(length(rvdam$op_id_pere)>0, "click on a dam"))								
        op_id_pere <- rvdam$op_id_pere
        thishpp <- getdamorigin(input, ldeval_origin=shiny_deval_list, op_id.=rvdam$op_id_pere)		
        downstream_mitigation_measure <- thishpp$mitigation_measure_no_id
        downstream_mitigation_measure <- dplyr::recode(downstream_mitigation_measure,
            `282`="water intake", 
            `283`= "Fish friendly turbine",
            `284`= "Fish adapted Management")
        
        fluidPage(
            div("Downstream migration information", style = paste("color:",I(PRIMARY),";font-size: 28px;"), align = "center"), 
            br(),
            fluidRow(
                HTML(	
                    "<div style = 'background-color: ",switch(input$dark_mode, "light" = "#e5e5e5","dark"="#1a1a1a"), "; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
                    paste(
                        "<p align='left'><li>", "HPP:<strong>", stringi::stri_trans_general(thishpp$hpp_name, "latin-ascii"),"</strong></li><br>",
                        "<li>","Code:<strong>", thishpp$hpp_id_original, "</strong></li><br>",												
                        "<li>","Downstream migration presence bypass:<strong>", thishpp$hpp_presence_bypass, "</strong></li><br>",
                        "<li>","Downstream migration presence bar rack:<strong>",thishpp$hpp_presence_of_bar_rack,  "</strong></li><br>",
                        "<li>","Bar rack space:<strong>",thishpp$hpp_bar_rack_space,  "</strong></li><br>",
                        "<li>","Surface bar rack:<strong>",thishpp$hpp_surface_bar_rack,  "</strong></li><br>",
                        "<li>","Inclination bar rack:<strong>",thishpp$hpp_inclination_bar_rack,  "</strong></li><br>",
                        "<li>","Presence bypass on bar rack:<strong>",thishpp$hpp_presence_bypass_trashrack,  "</strong></li><br>",
                        "<li>","Number of bypass on bar rack:<strong>",thishpp$hpp_nb_trashrack_bypass,"</strong></li><br>",
                        "<li>","Total flow in the bypass:<strong>",thishpp$hpp_total_flow_bypass,"</strong></li><br>")
                )
            ),br(),
            fluidRow(
                div("Downstream migration", style = "color:", style = paste("color:",I(PRIMARY),";font-size: 28px;"), align = "center"), 
                br(),
                HTML(	
                    "<div style = 'background-color: ",switch(input$dark_mode, "light" = "#e5e5e5","dark"="#1a1a1a"), "; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
                    paste(
                        "<li>","Water depth downstream:","<strong>", thishpp$po_downs_water_depth, "</strong></li><br>",
                        "<li>","Dam Height:","<strong>", thishpp$po_obstruction_height, "m</strong></li><br>",
                        "<li>","Mitigation measure for downstream migration:","<strong>", downstream_mitigation_measure, "</strong></li><br>",				
                        "</div>")				
                )
            )
        )
      })  #%>%
  #bindCache(list_deval(), rvdam) 
  
  output$htmldam <- renderUI({
        op_id_pere <- rvdam$op_id_pere
        thishpp <- getdamorigin(input, ldeval_origin = shiny_deval_list, op_id.=op_id_pere)
        # barrages attachés à cet ouvrage, il peut y en avoir plusieurs
        dams <- shiny_deval_list[[input$selectize_espece]][[input$selectize_secteur]][["datadam"]]
        
        # dam attached to this dam
        op_list <- op_id_pere
        l0 <- 0
        l <-length(op_list)								
        while (l>l0){
          l0 <- length(op_list)
          # we take father dam in dam tables (not only HPP)
          op_list <- c(op_list,dams$op_id[dams$op_op_id%in%op_list & !is.na(dams$op_op_id)])
          op_list <- unique(op_list)
          l <- length(op_list)
        }
        ouvrages_fils <- shiny_deval_list[[input$selectize_espece]][[input$selectize_secteur]][["tablehppdbeel"]] %>% 
            filter(op_op_id==op_id_pere) 
        op_list <- op_list[op_list!=op_id_pere]
        op_list <- op_list[op_list!=ouvrages_fils$op_id]
        # list loaded from global.R
        autres_ouvrages <-  shiny_deval_list[[input$selectize_espece]][[input$selectize_secteur]][["datadam"]] %>%
            filter(op_id %in% op_list) 
        Encoding(ouvrages_fils$hpp_name) <- "UTF-8"
        Encoding(autres_ouvrages$op_placename) <- "UTF-8"
        Encoding(thishpp$hpp_name)  <- "UTF-8"
        Encoding(thishpp$op_placename)  <- "UTF-8"
        Encoding(thishpp$author_last_update) <- "UTF-8"
        # this has been saved on Cedric Computer so always will be latin1
        ouvrages_fils$hpp_name <- stringi::stri_trans_general(ouvrages_fils$hpp_name, "latin-ascii")
        autres_ouvrages$op_placename <- stringi::stri_trans_general(autres_ouvrages$op_placename, "latin-ascii")
        
        fluidPage(
            div("Dam level information", style = "color:", style = paste("color:",I(PRIMARY),";font-size: 32px;"), align = "center"), 
            br(),
            HTML(paste(
                    "<div style = 'background-color: ",switch(input$dark_mode, "light" = "#e5e5e5","dark"="#1a1a1a"), "; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
                    "<p align='left'><li> Dam:<strong>",stringi::stri_trans_general(thishpp$op_placename,"latin-ascii"),"</strong></li><br>",
                    "<li>","Code:<strong>", thishpp$id_original, "</strong></li><br>",	
                    "<li>","HPP:<strong>", stringi::stri_trans_general(thishpp$hpp_name, "latin-ascii"),"</strong></li><br>",
                    "<li>","Code:<strong>", thishpp$hpp_id_original, "</strong></li><br>",												
                    "<li>","Joined dams (hpp):<strong>", paste(apply(ouvrages_fils[,c("hpp_name","hpp_id_original")], 1, paste, collapse="-"),collapse=""), "</strong></li><br>",
                    "<li>","Other joined dams:<strong>", paste(apply(autres_ouvrages[,c("op_placename", "id_original")], 1, paste, collapse="-"), collapse=""), "</strong></li><br>",
                    "<li>","Dam height:<strong>", thishpp$po_obstruction_height, "m</strong></li><br>",
                    "<li>","Comment on height:<strong>", paste(stringi::stri_trans_general(thishpp$author_last_update,"latin-ascii")," : ",thishpp$comment_update), "</strong></li><br>",
                    "</div>")
            )
        )
      }) #%>%   bindCache(list_deval_layer(), input$dark_mode) 
  
# TODO develop montepomi 
  output$table_montepomi <- DT::renderDataTable({
        datatable(mtcars)
      }) 
  
}

shinyApp(ui, server)
