library(shiny)
library(plotly)
library(gridlayout)
library(bslib)
library(DT)




#app qu'on veut garder
ui <- page_navbar(
  title = "MONTEPOMI",
  selected = "Resultats",
  collapsible = TRUE,
  theme = bslib::bs_theme(),
  sidebar = sidebar(
    title = "Filtres de selection",
    width = "250px",
    selectInput(
      inputId = "cut",
      label = "Espece",
      choices = list(
        "Lamproie" = "lamproie",
        "Anguille" = "anguille",
        "Aloses" = "aloses",
        "Saumon" = "saumon"
      ),
      selected = "saumon",
      width = "100%"
    ),
    selectInput(
      inputId = "mySelectInput",
      label = "Bassin",
      choices = list(
        "Scorff" = "Scorff",
        "Loire" = "Loire",
        "Vilaine" = "Vilaine"
      ),
      selected = "Scorff"
    ),
    "Lien vers formulaire demande d'ajout d'ouvrage"
  ),
  nav_panel(
    title = "Situation actuelle",
    grid_container(
      layout = c(
        "card_mont_resultats"
      ),
      gap_size = "10px",
      col_sizes = c(
        "0.78fr"
      ),
      row_sizes = c(
        "1fr"
      ),
      grid_card(
        area = "card_mont_resultats",
        card_header(h2(strong("Resume"))),
        card_body(
          grid_container(
            layout = c(
              "area0 area1"
            ),
            gap_size = "10px",
            col_sizes = c(
              "1fr",
              "1fr"
            ),
            row_sizes = c(
              "1.68fr"
            ),
            grid_card(
              area = "area0",
              card_header("Carte"),
              card_body(
                uiOutput(outputId = "dynamicUiOutput_mont_carte")
              )
            ),
            grid_card(
              area = "area1",
              card_header("Tableau"),
              card_body(DTOutput(outputId = "myTable", width = "100%"))
            )
          )
        )
      )
    )
  ),
  nav_panel(
    title = "Construction des scenarios",
    grid_container(
      layout = c(
        "area2        area3       ",
        "area2        button_zone ",
        "map_actuelle map_scenario"
      ),
      row_sizes = c(
        "260px",
        "0.78fr",
        "1.22fr"
      ),
      col_sizes = c(
        "1fr",
        "1fr"
      ),
      gap_size = "10px",
      grid_card(
        area = "area2",
        card_body(
          "Choisissez le ou les ouvrages (onglet)",
          uiOutput(outputId = "Carte_interactive")
        )
      ),
      grid_card(
        area = "area3",
        card_body(DTOutput(outputId = "scenario", width = "100%"))
      ),
      grid_card(
        area = "button_zone",
        card_body(
          actionButton(
            inputId = "myButton",
            label = "load",
            width = "100%"
          ),
          actionButton(inputId = "myButton", label = "Sauvegarde"),
          actionButton(
            inputId = "myButtoncalcule",
            label = "Calcule"
          ),
          actionButton(
            inputId = "myButton",
            label = "Choose folder"
          ),
          actionButton(
            inputId = "myButton",
            label = "Ouvrages aval"
          )
        )
      ),
      grid_card(
        area = "map_actuelle",
        card_body(uiOutput(outputId = "dynamicUiOutputcartegain"))
      ),
      grid_card(
        area = "map_scenario",
        card_body(plotOutput(outputId = "plot"))
      )
    )
  ),
  nav_panel(
    title = "Simulation des scenarios",
    grid_container(
      layout = c(
        "area_simul_mont .",
        ".               ."
      ),
      row_sizes = c(
        "1fr",
        "1fr"
      ),
      col_sizes = c(
        "1fr",
        "1fr"
      ),
      gap_size = "10px",
      grid_card(
        area = "area_simul_mont",
        card_body(uiOutput(outputId = "dynamicUiOutput"))
      )
    )
  )
)


server <- function(input, output) {
   
  
  
}

shinyApp(ui, server)
  

