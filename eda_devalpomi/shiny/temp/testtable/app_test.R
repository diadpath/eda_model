library(shiny)
library(leaflet)
library(DT)
library(shinyjs)
library(shinyFiles)
# options(shiny.fullstacktrace = TRUE) # nolint


# Sample data
data <- data.frame(
  id = 1:5,
  long = c(-122.4194, -73.935242, -0.1278, 2.3522, 139.6917),
  lat = c(37.7749, 40.730610, 51.5074, 48.8566, 35.6895),
  value = c(10, 20, 30, 40, 50)
)
getUsername <- function() {
  name <- Sys.info()[["user"]]
  return(name)
}
if (getUsername() == "marion.legrand") {
  eda_model_path <- "D:/Documents/Workspace_eclipse/eda_model/"
  montepomi_path <- "D:/Documents/Workspace_eclipse/montepomi/"
} else {
  eda_model_path <- "C:/workspace/eda_model"
  montepomi_path <- "C:/workspace/montepomi/"
}
ddatawd <- file.path(eda_model_path, "eda_devalpomi/shiny/data")
load(file = file.path(ddatawd, "newpred.Rdata")) # newpredallzero, newpredinit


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
      actionButton("save_btn", "Save Changes"),
      actionButton("load_btn", "Load Data"),
      selectInput(
        inputId = "selectinput_load_file",
        label = "Load existing file:",
        choices = ""
      )
    ),
    mainPanel(
      leafletOutput("output_mapview"),
      DTOutput(outputId = "dtoutput"),
      actionButton("clear_btn", "Clear table")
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
  selected_data <- reactiveVal(data.frame(id = integer(), value = numeric()))
  files <- reactive({
    input$save_btn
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

  # Render leaflet output_mapview
  output$output_mapview <- renderLeaflet({
    leaflet(data) %>%
      addTiles() %>%
      addCircleMarkers(
        lng = ~long, lat = ~lat, layerId = ~id,
        popup = ~ paste("ID:", id, "Value:", value)
      )
  })

  # Handle output_mapview click event
  observeEvent(input$output_mapview_marker_click, {
    click <- input$output_mapview_marker_click
    selected_point <- subset(
      data[, c("id", "value")],
      id == click$id
    )
    if (nrow(selected_point) > 0) {
      if (!selected_point$id %in% selected_data()$id) {
        selected_data(rbind(selected_data(), selected_point))
      } else {
        showNotification("Point déjà sélectionné!", type = "error")
      }
    }
  })

  # Display selected data
  output$dtoutput <- renderDT(
    datatable(
      data = selected_data(),
      editable = TRUE,
      selection = list(target = "column", disable = list(columns = c(1)))
    ),
    server = TRUE
  )

  # observeEvent(input$dtoutput_cell_edit, {
  #   info <- input$dtoutput_cell_edit
  #   i <- info$row
  #   j <- info$col
  #   v <- info$value
  #   selected_data(
  #     dplyr::mutate(
  #       .data = selected_data(),
  #       value = DT::coerceValue(v, selected_data()[i, j])
  #     )
  #   )
  #   selected_data <<- selected_data()
  # })


  observeEvent(input$dtoutput_cell_edit, {
    selected_data(editData(
      selected_data(),
      input$dtoutput_cell_edit, "dtoutput"
    ))
  })



  # Save selected data to a file
  observeEvent(input$save_btn, {
    if (length(folder_reactive()) == 0 | input$input_table_name == "") {
      showNotification("Need to select folder and file input", type = "error")
    } else {
      file_name <- paste0(input$input_table_name, "_", Sys.Date(), ".csv")
      write.csv(selected_data(),
        file = file.path(
          folder_reactive(),
          file_name
        ),
        row.names = FALSE
      )
      showNotification("Data saved successfully!", type = "message")
    }
  })

  # List saved files in the selected folder
  observe({
    if (length(files()) > 0) {
      updateSelectInput(session, "selectinput_load_file",
        label = "Load existing file:",
        choices = files(),
        selected = tail(files(), 1)
      )
    }
  }) # end observe


  # Load selected file
  observeEvent(
    input$load_btn,
    {
      if (length(folder_reactive()) == 0 | input$selectinput_load_file == "") {
        showNotification("Need to select folder and file input", type = "error")
      } else {
        file_path <- file.path(folder_reactive(), input$selectinput_load_file)
        if (file.exists(file_path)) {
          new_data <- read.csv(file_path)
          selected_data(new_data)
          showNotification("Data loaded successfully!", type = "message")
        } else {
          showNotification("Selected file not found!", type = "error")
        }
      }
    }
  )

  observeEvent(
    input$clear_btn,
    {
      selected_data(data.frame(id = integer(), value = numeric()))
      showNotification("Tableau nettoyé!", type = "message")
    }
  )
}



shinyApp(ui, server)
