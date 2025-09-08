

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
            textInput("input_folder_name", label = "Please choose a folder name") |>
                tooltip( bsicons::bs_icon("info-circle", title = "Format"),
                    "Ex : Vilaine1"),
            verbatimTextOutput("textoutput_folder_name"),
            textInput("input_table_name", label = "Please give a table name") |>
                tooltip( bsicons::bs_icon("info-circle", title = "Format"),
                    "Ex : scenario1"),
            verbatimTextOutput("textoutput_table_name"),
            actionButton("save_btn_mont2", "Save Changes"),
            actionButton("load_btn_mont2", "Load Data"),
            selectInput(
                inputId = "input_load_file_mont2",
                label = "Load existing file:",
                choices = ""
            )
        ),
        div(dataTableOutput("tableau_ouvrage_select"), style = "font-size:80%"), # sinon caractères trop gros
        actionButton("clear_tableau_ouvrage_select", "Clear table"),
        actionButton("load_ouvrage_aval", "Ouvrage aval"),
        actionButton("button_mont2_calcul", "Calcul",  class = "btn-primary btn-lg"),
    ))

choices_prod =  c("Densité actuelle"= "density_actu",
                  "Production actuelle" = "pred_n_actu",
                  "Gain de production" = "delta_pred_n",
                  "Gain de densité" = "delta_density",
                  "Production scénario" = "pred_n",
                  "Densité scénario" = "density",
                  "habitat" = "pred_habitat")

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
            sont les mêmes résultats mais en termes de gain de densité pour 100 m2." 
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
                                  )),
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

