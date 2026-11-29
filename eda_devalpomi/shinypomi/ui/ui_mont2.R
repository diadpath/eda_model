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
    selectizeInput(
        "search_ouvrage_carte_select",
        label = NULL,
        choices = NULL,
        multiple = FALSE,
        options = list(
            placeholder = "Rechercher un ouvrage (Code ROE)",
            plugins = "remove_button",
            closeAfterSelect = TRUE
        )
    ),
    leafletOutput("carte_ouvrage_select"),
    max_height = 400,
    min_height = 50
)

card_tableau_ouvrage_select <- card(
    full_screen = TRUE,
    card_header(
        "Tableau de modification des ouvrages",
        class = "d-flex justify-content-between align-items-center"
    ),
    max_height = 400,
    min_height = 50,
    layout_sidebar(
        fillable = TRUE,
        sidebar = sidebar(
            style = "font-size: 0.8rem;",
            div(class = "d-flex align-items-center gap-2",
                textInput("input_table_name", label = "Nom") |>
                    tooltip(
                        bsicons::bs_icon("info-circle", title = "Format"),
                        "Nom du tableau qui sera sauvegardé, Ex : scenario1"
                    ),
                div(
                    id = "small-select-mont2",
                    selectInput(
                        inputId = "input_load_file_mont2",
                        label = "Chargement de données existantes:",
                        choices = ""
                    )|> tooltip(
                        bsicons::bs_icon("info-circle", title = "Format"),
                        "Charger un tableau pour le sous-bassin."
                    ))),
            div(class = "d-flex align-items-center gap-2",
                actionButton(
                    "save_btn_mont2",
                    label = bsicons::bs_icon("save"),
                    class = "btn-warning btn-sm") |> 
                    tooltip("Sauver le tableau"),
                actionButton(
                    "load_btn_mont2",
                    label = bsicons::bs_icon("upload"),
                    class = "btn-primary btn-sm") |> 
                    tooltip("Charger le tableau sauvegardé"),
                actionButton("generate_btn_mont2", 
                             tagList(
                                 bsicons::bs_icon("magic"),
                             ),
                             class = "btn-success btn-sm") |>
                    tooltip("Génerer le tableau de reference (tous les ouvrages du bassin)"),
                actionButton("clear_tableau_ouvrage_select", 
                             tagList(
                                 bsicons::bs_icon("trash"),
                             ),
                             class = "btn-danger btn-sm") |>
                    tooltip("Effacer tableau")

            ),
            div(class = "d-flex align-items-center gap-2",
                actionButton("tableau_ouvrage_remove_line",
                             tagList(
                                 bsicons::bs_icon("table", class = "me-1"),
                                 bsicons::bs_icon("trash"),
                                 bsicons::bs_icon("cursor", class = "me-1")
                             ),
                             class = "btn-danger btn-lg") |>
                    tooltip("Effacer lignes cochées `supprime_ligne`"),
                actionButton("button_load_ouvrage_aval", 
                             tagList(
                                 bsicons::bs_icon("table", class = "me-1"),
                                 bsicons::bs_icon("bricks", class = "me-1"),
                                 bsicons::bs_icon("arrow-down")),
                             class = "btn-primary btn-lg") |>
                    tooltip("Charge tous les ouvrages en aval des ouvrages cochés `ouvrage_aval`"),
                actionButton("button_mont2_zero",
                             tagList(
                                 bsicons::bs_icon("table", class = "me-1"),
                                 bsicons::bs_icon("bricks"),
                                 bsicons::bs_icon("eraser-fill")
                             ),
                             class = "btn-secondary btn-lg") |>
                    tooltip("H = 0 pour tous les ouvrages du tableau")
            ),
            actionButton("button_mont2_calcul", 
                         tagList(
                             bsicons::bs_icon("play-fill"),
                             "Calcul"
                             
                         ),
                         class = "btn-primary btn-lg") |>
                tooltip("Lance le calcul pour le sous-bassin avec les valeurs du tableau")
        ),
        div(dataTableOutput("tableau_ouvrage_select"), style = "font-size:80%")# sinon caractères trop gros
    )
)


choices_prod <- c(
    "Densité actuelle" = "density_actu",
    "Production actuelle" = "pred_n_actu",
    "Gain de production" = "delta_pred_n",
    "Gain de densité" = "delta_density",
    "Production scénario" = "pred_n",
    "Densité scénario" = "density",
    "habitat" = "pred_habitat"
)

choices_dam_mode <- c(
    "Impact individuel" = "individual_dam_effect",
    "Scenario" = "scenario",
    "cluster" = "cluster"
)

card_carte_bassin_gain <- card(
    full_screen = TRUE,
    card_header(
        "Production",
        tooltip(
            bsicons::bs_icon("info-circle", title = "A propos du calcul"),
            "Pour afficher le gain cliquer sur le bouton calcul dans le tableau
            de sélection des ouvrages, pred_n, pred_n_actu, et delta_pred_n sont
            en nombre de juvéniles pour le scénario actuel, le scénario sans barrage,
            et le delta entre les deux. density, density_actu et delta density
            sont les mêmes résultats mais en termes de gain de densité pour 100 m2. Habitat est
            la médiane de la prédiction de la proportion des surfaces d'équivalent radier rapide
            par rapport à la surface totale d'habitat pour le saumon et la lamproie marine."
        ),
        class = "d-flex justify-content-between align-items-center"
    ),
    # plotlyOutput("flight_paths")
    
    layout_sidebar(
        fillable = TRUE,
        sidebar = sidebar(
            selectInput(
                inputId = "select_prod_type_mont2",
                label = "Choix des variables à afficher",
                choices = choices_prod,
                selected = choices_prod[6],
                multiple = FALSE,
            ),
            selectInput(
                inputId = "select_dam_mode_mont2",
                label = "Type affichage barrages",
                choices = choices_dam_mode,
                selected = choices_dam_mode[2],
                multiple = FALSE,
            ),
            input_switch(
                id = "affiche_ouvrage_mont2",
                label = "Affiche ouvrage",
                value = FALSE,
                width = 2
            )
        ),
        leafletOutput("carte_bassin_gain")
    ), # , height = "600px"
    max_height = 400,
    min_height = 50
)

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
    min_height = 50
)


tabpanelmont2 <- tabPanel(
    title = "Scenarios",
    layout_columns(
        card_carte_ouvrage_select, card_tableau_ouvrage_select,
        col_widths = c(5, 7)
    ),
    layout_columns(
        card_carte_bassin_gain, card_graphique_gain
    )
)
