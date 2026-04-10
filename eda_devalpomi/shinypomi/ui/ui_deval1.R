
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
      "La taille des points est proportionelle à la mortalité"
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
)