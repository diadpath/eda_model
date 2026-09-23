

card_carte_ouvrage_actu <- card(
    full_screen = TRUE,
    card_header(
        "Carte de l'effet des ouvrages",
        tooltip(
            bsicons::bs_icon("info-circle", title = "A propos du calcul"),
            "La taille des points est proportionelle au gain potentiel de
            l'enlèvement de l'ouvrage, calculé en nombre de juvéniles.
            Les gains d'ouvrages sont calculés pour 10 ouvrages du bassin les plus proches de la mer,
            ou pour les portions de cours d'eau dont le débit est supérieur à 50% du
            débit à l'embouchure."
        ),
        class = "d-flex justify-content-between align-items-center"
    ),
    selectizeInput(
        "search_ouvrage_carte_actu",
        label = NULL,
        choices = NULL,
        multiple = FALSE,
        options = list(
            placeholder = "Rechercher un ouvrage (Code ROE)",
            plugins = "remove_button",
            closeAfterSelect = TRUE
        )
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


tabpanelmont1 <- tabPanel("Situation actuelle",    
    accordion( 
        id = "accordion_situation_actuelle",
        open = iconv(c("Résumé","Résultats"),"UTF-8"),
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
            open=TRUE))) 


