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
        "Saumon" = "saumon",
        "Value5" = "value5"
      ),
      selected = "lamproie",
      width = "100%"
    ),
    selectInput(
      inputId = "mySelectInput",
      label = "Bassin",
      choices = list(
        "Bretagne" = "bretagne",
        "Loire" = "loire",
        "Sous-bassin" = "sous_bassin"
      )
    ),
    "Lien vers formulaire demande d'ajout d'ouvrage"
  ),
  nav_panel(
    title = "Resultats",
    grid_container(
      layout = c(
        "area3"
      ),
      gap_size = "10px",
      col_sizes = c(
        "0.78fr"
      ),
      row_sizes = c(
        "1fr"
      ),
      grid_card(
        area = "area3",
        card_header(
          h2(strong("Resume")),
          textOutput(outputId = "textOutput")
        ),
        card_body(
          selectInput(
            inputId = "mySelectInput",
            label = "Effet des ouvrages",
            choices = list(
              "Hauteur" = "a",
              "Hauteur + pap" = "b",
              "Abattement" = "value3"
            )
          ),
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
              card_body(uiOutput(outputId = "MAP_(cliquable)"))
            ),
            grid_card(
              area = "area1",
              card_header("Tableau (generate scenario)"),
              card_body(DTOutput(outputId = "myTable", width = "100%"))
            )
          )
        )
      )
    )
  ),
  nav_panel(
    title = "Simulation",
    grid_container(
      layout = c(
        "area2 area3      ",
        "area2 button_zone",
        "carte carte      "
      ),
      row_sizes = c(
        "260px",
        "0.86fr",
        "1.14fr"
      ),
      col_sizes = c(
        "1fr",
        "1fr"
      ),
      gap_size = "10px",
      grid_card(
        area = "carte",
        card_header(
          "RÃƒÂ©sumÃƒÂ©",
          textOutput(outputId = "RÃƒÂ©sumÃƒÂ©_scÃƒÂ©nario")
        ),
        card_body(uiOutput(outputId = "dynamicUiOutput"))
      ),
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
          actionButton(inputId = "myButton", label = "Save"),
          actionButton(
            inputId = "myButton",
            label = "Choose folder"
          ),
          actionButton(
            inputId = "myButton",
            label = "Ouvrages aval"
          )
        )
      )
    )
  ),
  nav_panel(title = "Empty Tab")
)


server <- function(input, output) {
   
  output$plot <- renderPlotly({
    plot_ly(
      diamonds[diamonds$cut == input$cut,], 
      x = ~carat
    ) |> 
    add_histogram() 
  })
  
}

shinyApp(ui, server)
  

