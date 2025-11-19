library(shiny)
library(leaflet)
library(DT)
library(shinyjs)
library(shinyFiles)
library(dplyr)
library(stringr)
library(sf)
# options(shiny.fullstacktrace = TRUE) # nolint




getusername <- function() {
  name <- Sys.info()[["user"]]
  return(name)
}
if (getusername() == "marion.legrand") {
  eda_model_path <- "D:/Documents/Workspace_eclipse/eda_model/"
  montepomi_path <- "D:/Documents/Workspace_eclipse/montepomi/"
} else {
  eda_model_path <- "C:/workspace/eda_model"
  montepomi_path <- "C:/workspace/montepomi/"
}
ddatawd <- file.path(eda_model_path, "eda_devalpomi/shiny/data")
load(file = file.path(ddatawd, "pred.Rdata"))
load(file = file.path(ddatawd,"resinit.Rdata"))
load(file = file.path(ddatawd,"dam_rios_shp.Rdata")) 
rivers <- resinit$dataset
# here I'm reusing the function from m_mapview_dam
# because the id order will be similar to the one in the mapview


# predallzero, predactu resinit
load(file.path(ddatawd, "rn.Rdata")) # rn

source(str_c(
  eda_model_path,
  "\\eda_devalpomi\\shiny\\functions\\m_mapview_river.R"
))
source(str_c(
  eda_model_path,
  "\\eda_devalpomi\\shiny\\functions\\m_mapview_dam.R"
))
layer <- m_create_dam_layer(
  dam_rios_sub. = resinit$dam_rioss,
  dam_rios_shp. = dam_rios_shp
)
dam_data <- layer |>
  sf::st_drop_geometry() |>
  select( -hpred, -googlemapscoods, -source_h_chute)

# Reactive data storage for selected points

ui <- fluidPage(
  useShinyjs(),
  sidebarLayout(
    sidebarPanel(
      shinyDirButton(
        "folder_path_btn",
        "Choose folder",
        "Please select a folder"
      ),
      verbatimTextOutput("textoutput_folder_selected"),
      textInput("input_table_name", label = "Please give a name"),
      verbatimTextOutput("textoutput_table_name"),
      actionButton("save_btn_mont2", "Save Changes"),
      actionButton("load_btn_mont2", "Load Data"),
      selectInput(
        inputId = "selectinput_load_file",
        label = "Load existing file:",
        choices = ""
      )
    ),
    mainPanel(
      leafletOutput("carte_ouvrage_select"),
      DT::dataTableOutput(outputId = "tableau_ouvrage_select"),
      actionButton("clear_tableau_ouvrage_select", "Clear table")
    )
  )
)

server <- function(input, output, session) {
  # TODO ?maybe save files on the server also for corrections
  volumes <- c(Home = "~", getVolumes()())
  shinyDirChoose(input,
    "folder_path_btn",
    roots = volumes, session = session
  )
  folder_reactive <- reactive({
    if (is.null(input$folder_path_btn)) {
      return(NULL)
    }
    return(parseDirPath(volumes, input$folder_path_btn))
  })

  selected_dam <- reactiveVal(dam_data[0, ])

  files <- reactive({
    input$save_btn_mont2
    if (is.null(input$folder_path_btn)) {
      return(NULL)
    } else {
      return(list.files(folder_reactive(),
        pattern = "*\\.csv",
        full.names = FALSE
      ))
    }
  })


  output$textoutput_folder_selected <- renderText({
    folder_reactive()
  })

  output$textoutput_table_name <- renderText({
    input$input_table_name
  })


  # Render leaflet carte_ouvrage_select
  output$carte_ouvrage_select <- renderLeaflet({
    m_mapview_dam(layer,
      dark_mode = "dark"
    )@map
  })

  # Handle carte_ouvrage_select click event
  observeEvent(input$carte_ouvrage_select_marker_click, {
    click <- input$carte_ouvrage_select_marker_click
    selected_point <- subset(
      dam_data[, c("id", "id_original", "op_placename", "po_obstruction_height", "po_presence_pass", "ouvrage_aval")],
      id == click$id
    )
    if (nrow(selected_point) > 0) {
      if (!selected_point$id %in% selected_dam()$id) {
        selected_dam(rbind(selected_dam(), selected_point))
      } else {
        showNotification("Point déjà sélectionné!", type = "error")
      }
    }
  })

  # Display selected data
  output$tableau_ouvrage_select <- renderDT(
    datatable(
      data = selected_dam(),
      editable = TRUE,
      selection = list(target = "column", disable = list(columns = c(1, 2, 3)))
    ),
    server = TRUE
  )


  observeEvent(input$tableau_ouvrage_select_cell_edit, {
    selected_dam(
      editData(
        selected_dam(),
        input$tableau_ouvrage_select_cell_edit, "tableau_ouvrage_select"
      )
    )
  })



  # Save selected dam to a file
  observeEvent(input$save_btn_mont2, {
    if (length(folder_reactive()) == 0 | input$input_table_name == "") {
      showNotification("Il faut sélectionner le dossier et le fichier",
        type = "error"
      )
    } else {
      file_name <- paste0(input$input_table_name, "_", Sys.Date(), ".csv")
      write.csv(selected_dam(),
        file = file.path(
          folder_reactive(),
          file_name
        ),
        row.names = FALSE
      )
      showNotification("Enregistrement réussi!", type = "message")
    }
  })

  # List saved files in the selected folder
  observe({
    if (length(files()) > 0) {
      updateSelectInput(session, "selectinput_load_file",
        label = "Chargement du fichier:",
        choices = files(),
        selected = tail(files(), 1)
      )
    }
  }) # end observe


  # Load selected file
  observeEvent(
    input$load_btn_mont2,
    {
      if (length(folder_reactive()) == 0 | input$selectinput_load_file == "") {
        showNotification("Il faut sélectionner le dossier et le fichier",
          type = "error"
        )
      } else {
        file_path <- file.path(folder_reactive(), input$selectinput_load_file)
        if (file.exists(file_path)) {
          new_dams <- read.csv(file_path)
          selected_dam(new_dams)
          showNotification("Chargement réussi!", type = "message")
        } else {
          showNotification("Fichier sélectionné introuvable!", type = "error")
        }
      }
    }
  )

  observeEvent(
    input$clear_tableau_ouvrage_select,
    {
      selected_dam(data.frame(
        dam_data[0, ]
      ))
      showNotification("Tableau nettoyé!", type = "message")
    }
  )
}



shinyApp(ui, server)
