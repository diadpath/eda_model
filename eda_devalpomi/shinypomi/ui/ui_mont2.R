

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
    leafletOutput("carte_ouvrage_select"),     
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
    layout_sidebar(
        fillable = TRUE,
        sidebar = sidebar (
            textInput("input_folder_name", label = "Nom du répertoire") |>
                tooltip( bsicons::bs_icon("info-circle", title = "Format"),
                    "Ex : Vilaine1"),
            verbatimTextOutput("textoutput_folder_name"),
            textInput("input_table_name", label = "Nom du tableau") |>
                tooltip( bsicons::bs_icon("info-circle", title = "Format"),
                    "Ex : scenario1"),
            verbatimTextOutput("textoutput_table_name"),
            actionButton("save_btn_mont2", "Sauvegarder"),
            selectInput(
                inputId = "input_load_file_mont2",
                label = "Chargement de données existantes:",
                choices = ""
            ),
            actionButton("load_btn_mont2", "Charger")
        ),
        div(dataTableOutput("tableau_ouvrage_select"), style = "font-size:80%"), # sinon caractères trop gros
        actionButton("clear_tableau_ouvrage_select", "Effacer tout"),
        actionButton("tableau_ouvrage_remove_line", "Effacer ligne"),
        actionButton("button_load_ouvrage_aval", "Ouvrages aval"),
        actionButton("button_mont2_zero", "h=0"),
        actionButton("button_mont2_calcul", "Calcul",  class = "btn-primary btn-lg"),
    ))

choices_prod =  c("Densité actuelle"= "density_actu",
                  "Production actuelle" = "pred_n_actu",
                  "Gain de production" = "delta_pred_n",
                  "Gain de densité" = "delta_density",
                  "Production scénario" = "pred_n",
                  "Densité scénario" = "density",
                  "habitat" = "pred_habitat")

choices_dam_mode <- c("Impact individuel" = "individual_dam_effect",
                      "Scenario" = "scenario",
                      "cluster" = "cluster")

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
    #plotlyOutput("flight_paths")

    layout_sidebar(fillable = TRUE, 
                   sidebar = sidebar(
                   selectInput(inputId = "select_prod_type_mont2",
                               label = "Choix des variables à afficher",
                                  choices =  choices_prod,
                                  selected = choices_prod[6],
                                  multiple = FALSE,
                                  ),
                   selectInput(inputId = "select_dam_mode_mont2",
                               label = "Type affichage barrages",
                               choices =  choices_dam_mode,
                               selected = choices_dam_mode[2],
                               multiple = FALSE,
                   ),
                   input_switch(id = "affiche_ouvrage_mont2", 
                                label = "Affiche ouvrage",
                                value = FALSE, 
                                width = 2)),
                   
    leafletOutput("carte_bassin_gain")), # , height = "600px"  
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


tabpanelmont2 <- tabPanel("Scenarios",
    layout_columns(
        card_carte_ouvrage_select, card_tableau_ouvrage_select,
        col_widths =c(5,7)
    ),
    layout_columns(
        card_carte_bassin_gain , card_graphique_gain))

