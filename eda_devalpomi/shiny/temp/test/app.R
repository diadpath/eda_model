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
    selectInput(
      inputId = "SelectInput_historique",
      label = "Scenario",
      choices = list("Historique" = "historique", "Actuel" = "actuel")
    ),
    sliderInput(
      inputId = "inputId",
      label = "Periode",
      min = 1960,
      max = 2024,
      value = 2024,
      width = "100%"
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
              "Hauteur chute cumulee" = "a",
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
              card_body(uiOutput(outputId = "dynamicUiOutput"))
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
    title = "Simulation",
    grid_container(
      layout = c(
        "area2 area3",
        "area1 area1",
        "carte carte"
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
        area = "area1",
        card_header(),
        card_body(
          grid_container(
            layout = c(
              "area1 area0"
            ),
            gap_size = "10px",
            col_sizes = c(
              "1fr",
              "1fr"
            ),
            row_sizes = c(
              "1.72fr"
            ),
            grid_card(
              area = "area0",
              card_body(
                radioButtons(
                  inputId = "myRadioButtons",
                  label = "Choix du scÃƒÂ©nario hauteur de chute",
                  choices = list(
                    "RÃƒÂ©duction de 25%" = "b",
                    "RÃƒÂ©uction  de 50%" = "value3",
                    "RÃƒÂ©duction de 75%" = "value4",
                    "RÃƒÂ©duction  de 100%" = "value5"
                  ),
                  width = "50%"
                )
              )
            ),
            grid_card(
              area = "area1",
              card_body(
                radioButtons(
                  inputId = "myRadioButtons",
                  label = "Choix scÃƒÂ©nario efficacitÃƒÂ© des passes",
                  choices = list("25%" = "value4", "50%" = "a", "75%" = "value3"),
                  width = "100%"
                )
              )
            )
          )
        ),
        card_footer()
      ),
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
          "Choisissez le ou les ouvrages (onglet densitÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â© / distribution)",
          uiOutput(outputId = "dynamicUiOutput")
        )
      ),
      grid_card(
        area = "area3",
        card_body(DTOutput(outputId = "myTable", width = "100%"))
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
  

