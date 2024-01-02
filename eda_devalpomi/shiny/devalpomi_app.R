library(shiny)
library(bslib)
library(dplyr)
library(lubridate)
library(plotly)
library(chiflights22)
library(histoslider)
library(rlang)

SLIDER_HEIGHT <- 150
CHOICES <- list(
    espece = c(        
        "Anguille Europeenne" = "ang",
        "Saumon Atlantique" = "sat"
    ),
    secteur = c(
        "Loire",
        "Loire-Vendée",
        "Bretagne",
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
        c("TRUE","FALSE")
)


sidebar_acc <- accordion(
    open = c("Espece","Secteur","Migration"),
    accordion_panel(
        "Espece",
        icon = fontawesome::fa("fish-fins"),
        uiOutput("devalpomi_reset"),
        selectizeInput(
            "selectize_espece", "Espece",
            choices = CHOICES$espece,
            multiple = TRUE,
            options = list(plugins = "remove_button", closeAfterSelect = TRUE)
        )    
    ),
    accordion_panel(
        "Secteur",
        icon = fontawesome::fa("arrow-trend-up"),
        uiOutput("secteur_reset"),
        selectizeInput(
            "selectize_secteur", "Secteur",
            choices = CHOICES$secteur,
            multiple = TRUE,
            options = list(plugins = "remove_button", closeAfterSelect = TRUE)
        )  
    ),
    accordion_panel(
        "Migration",
        icon = fontawesome::fa("earth-europe"),
        uiOutput("migration_reset"),
        selectizeInput(
            "selectize_migration", "Migration",
            choices = CHOICES$migration,
            multiple = TRUE,
            options = list(plugins = "remove_button", closeAfterSelect = TRUE)
        ),
        plotlyOutput("plotlyeelmig")
    ),
    accordion_panel(
        "Répartition",
        icon = fontawesome::fa("truck"),
        selectizeInput(
            "selectize_repartion", "Migration",
            choices =CHOICES$repartition, # TODO ADAPT WHEN SALMO OR EEL
            multiple = TRUE,
            options = list(plugins = "remove_button", closeAfterSelect = TRUE)
        )
    # TODO probablement uiOutput(graphe migration)
    ),
    accordion_panel(
        "Ouvrages potentiels",
        icon = fontawesome::fa("question"),
        selectizeInput(
            "selectize_ouvrages_potentiels", "Ouvrages potentiels",
            choices = c("oui"=CHOICES$ouvrages_potentiels[1],"non"=CHOICES$ouvrages_potentiels[2]),# TRUE FALSE 
            multiple = TRUE,
            options = list(plugins = "remove_button", closeAfterSelect = TRUE)
        )
    ),
    accordion_panel(
        "Filtres",
        icon = fontawesome::fa("sliders"),
        input_histoslider(
            "histoslider_distance_sea", "Distance mer",
            # TODO check ouvrages c'est probablement une autre variable
            ouvrages$distance_sea,  #
            height = SLIDER_HEIGHT,
            options = list(handleLabelFormat = "0d")
        ),
        input_histoslider(
            "histoslider_prod_amont", "Production en amont",
            # TODO check ouvrages c'est probablement une autre variable
            ouvrages$upstream_production,
            height = SLIDER_HEIGHT,
            options = list(handleLabelFormat = "0d")
        ),
        input_histoslider(
            "histoslider_taux_mortalite_ouvrage", "Taux mortalité ouvrage",
            # TODO check ouvrages c'est probablement une autre variable
            ouvrages$taux_mortalite,
            height = SLIDER_HEIGHT,
            breaks = "months",
            options = list(handleLabelFormat = "%b %e")
        )
    )
)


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
    leafletOutput("carte_mortalite") # , height = "600px"  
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
    dataTableOutput("tableau_mortalite_ouvrage")
)

navset_card_mortalite_ouvrage <- navset_card_underline(
    title = "Mortalité à l'ouvrage",
    full_screen = TRUE,
    id = "navset_card_ouvrage",
    # TODO check if sidebar needed (c'est un onglet qui se ferme à droite)
    sidebar = sidebar(
        position = "right",
        open = FALSE,      
        conditionalPanel(
            "input.navset_card_ouvrage === 'Debits'",
            uiOutput('stationhydroreference', as_fill_carrier()) # as_fill_carrier add a fill property to a tab
        ),
        conditionalPanel(
            "input.navset_card_ouvrage === 'Taux de moralite'",
            dataTableOutput("turbinetable"),
            dataTableOutput("calculationcodetable")
        ),
        conditionalPanel(
            "input.navset_card_ouvrage === 'Caracteristiques des migrants'",
            plotlyOutput('plotlysexeel')
        )
    ),
    nav_panel(
        "Debits",
        plotlyOutput('plotlyflow'),
        tooltip(bsicons::bs_icon("info-circle", title = "A propos des débits"),
            "Proportion du débit passant au niveau des déversoirs de l'ouvrage et dans les turbines pour chaque débit classé.")            
    ),
    nav_panel(
        "Taux de moralite",
        plotlyOutput("plotlyquantileflowmortality"),
        tooltip(bsicons::bs_icon("info-circle", title = "A propos des mortalités par débit classés"),
            "Taux de mortalité à l'ouvrage en fonction des débits classés.")
    
    ),
    nav_panel(
        "Caracteristiques des migrants",
        plotlyOutput("plotlysizeeel"),        
        tooltip(bsicons::bs_icon("info-circle", title = "A propos des données de migration"),
            "Structure en taille des migrants."),   
    ),
    nav_panel(
        "Caracteristiques de l'ouvrage",
        # TODO voir si ça mets bien side by side https://rstudio.github.io/bslib/articles/filling/index.html
        layout_columns(uiOutput("htmltrashrack",  as_fill_carrier()),  
            uiOutput("htmldam",  as_fill_carrier()))
    )    

# TODO voir comment ça s'agence ....    
)


PRIMARY <- "#0675DD"

ui <- page_navbar(
    theme = bs_theme(
        preset = "shiny",
        "primary" = PRIMARY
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
    sidebar = sidebar(width = 275, sidebar_acc),
    nav_spacer(),
    nav_panel(
        "devalpomi",
        uiOutput("value_boxes"),
        layout_columns(
            card_carte_mortalite, card_tableau_mortalite_ouvrage
        ),
        navset_card_mortalite_ouvrage
    ),
    nav_panel(
        "montepomi",
        card(
            card_header("MONTEPOMI"),            
            DT::dataTableOutput("table_montepomi")
        )
    ),
#    nav_item(
#        tags$a(
#            tags$span(
#                bsicons::bs_icon("code-slash"), "Source code"
#            ),
#            href = "https://github.com/rstudio/bslib/tree/main/inst/examples/flights",
#            target = "_blank"
#        )
#    ),
    nav_item(
        input_dark_mode(id = "dark_mode", mode = "light")
    )
)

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
      selectize_caracteristique_ouvrage = updateSelectInput,
      selectize_ouvrages_potentiels = updateSelectInput
  )
  input_numeric_vars <- list(
      histoslider_distance_sea = update_histoslider,
      histoslider_prod_amont = update_histoslider,
      histoslider_taux_mortalite_ouvrage = update_histoslider
  )
  input_vars <- c(
      input_discrete_vars,
      input_numeric_vars
  )
  
  filter_index <- function(d) {
    idx <- rep(TRUE, nrow(d))
    for (var in names(d)) {
      idx <- idx & filter_col(d, var)
    }
    idx & !is.na(idx)
  }
  
  filter_col <- function(d, var) {
    vals <- d[[var]]
    input_val <- input[[var]]
    if (is.null(input_val) || identical(input_val, "")) {
      return(TRUE)
    }
    
    if (is.character(vals) || is.factor(vals) || is.logical(vals)) {
      return(d[[var]] %in% input_val)
    }
    
    # N.B. between() will remove NAs, which we probably don't
    # want to remove until the slider is considered 'active'
    rng <- range(vals, na.rm = TRUE)
    active <- isTRUE(rng[1] <= input_val[1] || input_val[2] <= rng[2])
    
    if (!active) {
      return(TRUE)
    }
    
    dplyr::between(vals, input_val[1], input_val[2])
  }
  
  # Set up a listener for each input that effectively says update
  # every other input when my value changes
  lapply(names(input_vars), function(var) {
        # We don't want updates to other variables to then
        # cause an update to this variable
        do_update <- reactiveVal(TRUE)
        
        observeEvent(input[[var]], ignoreInit = TRUE, ignoreNULL = FALSE, {
              
              if (!do_update()) return()
              do_update(FALSE)
              on.exit(do_update(TRUE), add = TRUE)
              
              d <- flights[filter_index(flights), ]
              if (nrow(d) == 0) return()
              
              other_vars <- setdiff(names(input_vars), var)
              lapply(other_vars, function(v) {
                    
                    input_val <- input[[v]]
                    update_input_func <- input_vars[[v]]
                    
                    if (v %in% names(input_discrete_vars)) {
                      choices <- CHOICES[[v]] %||% sort(unique(d[[v]]))
                      selected <- input_val %||% CHOICES[[v]][CHOICES[[v]] == ""]
                      
                      update_input_func(
                          inputId = v, choices = choices,
                          selected = selected
                      )
                    } else {
                      update_input_func(
                          id = v,
                          values = d[[v]],
                          start = input_val[1],
                          end = input_val[2]
                      )
                    }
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
        #espece. <-"eel"; basin.<-"Loire";repartion. <-"current"; migration. <- "Vilaine"
        espece. <- input$selectize_selectize_espece
        basin. <- input$selectize_secteur
        repartition.=input$selectize_repartition
        migration.=input$selectize_migration
        model_missing.=input$selectize_ouvrage_potentiel
        shiny_deval_list[[espece.]][[basin.]][[repartition.]][[migration.]][[model_missing.]]
        #TODO filter here according to histosliders
      })
  list_deval_layer <- reactive({
        espece. <- input$selectize_selectize_espece
        basin. <- input$selectize_secteur
        repartition.=input$selectize_repartition
        migration.=input$selectize_migration
        model_missing.=input$selectize_ouvrage_potentiel
        get_mortouvrage_layer(
            shiny_list=shiny_deval_list,
            espece.,
            basin.,
            repartition.,
            migration.,
            model_missing.="FALSE")
        #TODO filter here according to histosliders
      })
  
  
  summary_vals <- reactive({
        summarize_devalpomi(ldeval=list_deval(),species=input$selectize_selectize_espece)
      })
  
  output$value_boxes <- renderUI({
            vals <- summary_vals() # a list
            box_mortalite_bassin <- value_box(
                title = "MORTALITE BASSIN",
                value = paste0(vals$Ndagger(sumnbmort), 
                    switch(input$espece,"eel"="anguilles argentées","sat"="smolts"),
                    switch(input$espece,"eel"="mortes","sat"="morts")),
                tags$p(paste("Pourcentage mortalité du bassin", vals$T_dagger)),
                showcase = bsicons::bs_icon("hypnotise")
            )                        
            
            box_mortalite_ouvrage <- value_box(
                title = "AU DROIT DES OUVRAGES",
                paste("Taux de mortalité moyen", vals$mean_tau),
                sprintf("Parcours aval, taux mortalité %s (%s) pour les parcours en amont du premier ouvrage", vals$mean_tau_zetta, vals$mean_tau_zetta_up),
                showcase = bsicons::bs_icon("sign-dead-end")
            )              
            
            box_production <- value_box(
                title="PRODUCTION DU BASSIN",
                sprintf("Production %s, avec %s % produits en aval des premiers ouvrages",vals$N,vals$Ndown),        
                showcase = bsicons::bs_icon("water")
            )
            
            layout_columns(class = "mb-0", box_mortalite_bassin, box_mortalite_ouvrage, box_production)
          }) %>%
# here list_deval will always be the same, there is no side effect of using summary_vals() so this avoid unnecessary computation
      bindCache(list_deval())
  
  output$ploteelmig <- renderPlotly({
        req(input$selectize_migration)
        g <- ggplot(mf, aes(Q, Percentage, fill=loc)) +
            geom_line(aes(color = loc)) + 
            geom_point(aes(color=loc)) +
            geom_col( alpha=0.5, data= subset(mf, loc==input$selectize_migration), show.legend =FALSE)+
            scale_colour_manual(values=c(greensudo,orangesudo,bluesudo))+
            scale_fill_manual(values=c(greensudo,orangesudo,bluesudo)) +
            theme_bw()
        plotly_base(g, ggplot=TRUE)
      })
  
# TODO test me
  output$carte_mortalite <- renderLeaflet({  
            m_map(
                list_deval_layer,
                dark_mode = input$dark_mode)
            
          }) %>%
      bindCache(list_deval_layer(), input$dark_mode)
  
  # reactive part on leaflet 
  
  ## reactive values
  rvdam <-reactiveValues()
  rvdam$op_id_pere <- vector()
  
  observeEvent(input$tableau_mortalite_ouvrage_rows_selected, {
        #browser()   	
        table_hpp <- list_deval_layer()$mortouvrage_layer
        
        table_hpp <- table_hpp  %>%	
            filter(!is.na(mort_rate)) %>%
            arrange(desc(potential_nb_killed)) 
        # test : row_selected <- table_hpp[1,]
        row_selected <- table_hpp[input$tableau_mortalite_ouvrage_rows_selected,]
        
        proxy <- leafletProxy('carte_mortalite')
        if (! is.null(rvdam$op_id_pere)){
          # a dam was already selected 
          proxy %>% removeMarker(layerId = "pulsemarkerlayer") %>% 									       
              addPulseMarkers( lng = st_coordinates(row_selected)[1], 
                  lat = st_coordinates(row_selected)[2], 
                  layerId = "pulsemarkerlayer",          
                  icon = makePulseIcon(color = greensudo,
                      iconSize =  10, 
                      animate = TRUE, 
                      heartbeat = 3))						
        } else {				
          
          proxy %>%  									       
              addPulseMarkers( lng = st_coordinates(row_selected)[1], 
                  lat = st_coordinates(row_selected)[2], 
                  layerId = "pulsemarkerlayer",          
                  icon = makePulseIcon(color = greensudo,
                      iconSize =  10, 
                      animate = TRUE, 
                      heartbeat = 3))			}
        # finally set the reactive value
        rvdam$op_id_pere <- row_selected$op_id       
      }) %>% bindCache(list_deval_layer(), input$dark_mode)

  observeEvent(input$carte_mortalite_marker_click,  {			
            
        # set the id in reactive value -------------------------
        rvdam$op_id_pere <- input$carte_mortalite_marker_click$id	
                
        table_hpp <- list_deval_layer()$mortouvrage_layer
        
        table_hpp <- table_hpp  %>%	
            filter(!is.na(mort_rate)) %>%
            arrange(desc(potential_nb_killed)) 
        # test : row_selected <- table_hpp[1,]
        row_selected <- table_hpp[table_hpp$op_id==rvdam$op_id_pere,]
        
        # this is the same process as for datatable, remove and add marker
        proxy <- leafletProxy('carte_mortalite')
        if (! is.null(rvdam$op_id_pere)){
          # a dam was already selected 
          proxy %>% removeMarker(layerId = "pulsemarkerlayer") %>% 									       
              addPulseMarkers( lng = st_coordinates(row_selected)[1], 
                  lat = st_coordinates(row_selected)[2], 
                  layerId = "pulsemarkerlayer",          
                  icon = makePulseIcon(color = greensudo,
                      iconSize =  10, 
                      animate = TRUE, 
                      heartbeat = 1))						
        } else {				
          
          proxy %>%  									       
              addPulseMarkers( lng = st_coordinates(row_selected)[1], 
                  lat = st_coordinates(row_selected)[2], 
                  layerId = "pulsemarkerlayer",          
                  icon = makePulseIcon(color = greensudo,
                      iconSize =  10, 
                      animate = TRUE, 
                      heartbeat = 1))			}
        
      }) %>% bindCache(list_deval_layer(), input$dark_mode)
  
  
# TODO test me
  observe (output$tableau_mortalite_ouvrage <- renderDT({
                
                if (length(rvdam$op_id_pere)==0){							
                  dt <- fun_tableau_mortalite_ouvrage(ldeval=list_deval_layer(), selected_dam=NULL,selected_dam=NULL)
                } else {
                  dt <-fun_tableau_mortalite_ouvrage(ldeval=list_deval_layer(), selected_dam=rvdam$op_id_pere)							
                }
                return(dt)						
              })			 %>%
          bindCache(list_deval_layer(), input$dark_mode)
  )
  # TODO adapt dark mode
  # TODO test me
  output$plotlyflow <- renderPlotly({   
            validate(need(length(rvdam$op_id_pere)>0, "click on a dam"))
            funplotly_flow(ldeval = list_deval(), op_id. = rvdam$op_id_pere)          
          }) %>%
      bindCache(list_deval(), input$dark_mode)
  # TODO test me
  output$plotlyquantileflowmortality <- renderPlotly({
            validate(need(length(rvdam$op_id_pere)>0, "click on a dam"))
            funplotly_flowmortality(ldeval = list_deval(), op_id.= rvdam$op_id_pere)
          }) %>%
      bindCache(list_deval(), input$dark_mode)
  # TODO adapt dark mode, this is ggplot not plotly
  # TODO test me
  output$plotlysizeeel <- renderPlotly({
            validate(need(length(rvdam$op_id_pere)>0, "click on a dam"))
            funplotly_sizeeel(ldeval = list_deval(), op_id. = rvdam$op_id_pere)
            # check because this function returns a ggplot
          }) %>%
      bindCache(list_deval(), input$dark_mode) 
  # TODO test me
  output$plotlysexeel <- renderPlotly({
            validate(need(length(rvdam$op_id_pere)>0, "click on a dam"))
            funplotly_sexeel(ldeval=list_deval(), op_id.=rvdam$op_id_pere)
            # check because this function returns a ggplot
          }) %>%
      bindCache(list_deval(), input$dark_mode) 
  
  
  output$calculationcodetable <-  renderDT({
        datatable(calculation_code_table,rownames=FALSE)
      })
  # TODO je ne pense pas avoir à passer dark_mode dans bind_Cache
  output$turbinetable <- renderDT({
            turbinetable(ldeval=list_deval(), selected_dam=rvdam$op_id_pere)
          }) %>%
      bindCache(list_deval()) 
  
  output$stationhydroreference <-  renderUI({
            validate(need(length(rvdam$op_id_pere)>0, "click on a dam"))
            tt <- getdam(ldeval=list_deval(), op_id.=rvdam$op_id_pere)
            fluidPage(
                div("Flow extrapolation", style = "color:#92d050;font-size: 32px;", align = "center"), 
                br(),
                HTML(
                    paste(	
                        "<div style = 'background-color: #EDA479; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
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
          }) %>%
      bindCache(list_deval()) 
  
  
  output$htmltrashrack <- renderUI({              
            #browser()
            validate(need(length(rvdam$op_id_pere)>0, "click on a dam"))								
            op_id_pere <- rvdam$op_id_pere
            thishpp <- getdam(ldeval=list_deval(), op_id.=rvdam$op_id_pere)		
            downstream_mitigation_measure <- thishpp$mitigation_measure_no_id
            downstream_mitigation_measure <- dplyr::recode(downstream_mitigation_measure,
                `282`="water intake", 
                `283`= "Fish friendly turbine",
                `284`= "Fish adapted Management")
            
            fluidPage(
                div("Downstream migration information", style = "color:#92d050;font-size: 32px;", align = "center"), 
                br(),
                fluidRow(
                    HTML(	
                        "<div style = 'background-color: #67DBE6; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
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
                    div("Downstream migration", style = "color:#92d050;font-size: 32px;", align = "center"), 
                    br(),
                    HTML(	
                        "<div style = 'background-color: #67DBE6; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
                        paste(
                            "<li>","Water depth downstream:","<strong>", thishpp$po_downs_water_depth, "</strong></li><br>",
                            "<li>","Dam Height:","<strong>", thishpp$po_obstruction_height, "m</strong></li><br>",
                            "<li>","Mitigation measure for downstream migration:","<strong>", downstream_mitigation_measure, "</strong></li><br>",				
                            "</div>")				
                    )
                )
            )
          }) %>%
      bindCache(list_deval()) 
  
  output$htmldam <- renderUI({
            ldeval=list_deval_layer()  
            datadam <- ldeval$datadam
            dams <-  datadam %>% 
                filter(op_id==op_id_pere) 
            # dam attached to this dam
            
            # dam attached to this dam
            op_list <- op_id_pere
            l0 <- 0
            l <-length(op_list)								
            while (l>l0){
              l0 <- length(op_list)
              # we take father dam in dam tables (not only HPP)
              op_list <- c(op_list,dams[!is.na(dams$op_op_id),"op_op_id"])
              op_list <- c(op_list,shiny_deval_list$datadam$op_id[shiny_deval_list$datadam$op_op_id%in%op_list & !is.na(shiny_deval_list$datadam$op_op_id)])
              op_list <- unique(op_list)
              l <- length(op_list)
            }
            
            ouvrages_fils <- shiny_deval_list$tablehppdbeel %>% 
                filter(op_op_id==op_id_pere) 
            op_list <- op_list[op_list!=op_id_pere]
            op_list <- op_list[op_list!=ouvrages_fils$op_id]
            # list loaded from global.R
            autres_ouvrages <- shiny_deval_list$datadam %>% filter(op_id %in% op_list) 
            Encoding(ouvrages_fils$hpp_name) <- "UTF-8"
            Encoding(autres_ouvrages$op_placename) <- "UTF-8"
            Encoding(thishpp$hpp_name)  <- "UTF-8"
            Encoding(thishpp$op_placename)  <- "UTF-8"
            Encoding(thishpp$author_last_update) <- "UTF-8"
            # this has been saved on Cedric Computer so always will be latin1
            ouvrages_fils$hpp_name <- stringi::stri_trans_general(ouvrages_fils$hpp_name, "latin-ascii")
            autres_ouvrages$op_placename <- stringi::stri_trans_general(autres_ouvrages$op_placename, "latin-ascii")
            
            fluidPage(
                div("Dam level information", style = "color:#92d050;font-size: 32px;", align = "center"), 
                br(),
                HTML(paste(
                        "<div style = 'background-color: #67DBE6; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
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
          }) %>%
      bindCache(list_deval()) 
  
# TODO develop montepomi 
  output$table_montepomi <- DT::renderDataTable({
        datatable(mtcars)
      }) 
  
}

shinyApp(ui, server)
