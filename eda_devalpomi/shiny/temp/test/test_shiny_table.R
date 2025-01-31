library(shiny)
library(leaflet)
library(DT)
library(shinyjs)
library(shinyFiles)

# Sample data
data <- data.frame(
    id = 1:5,
    long = c(-122.4194, -73.935242, -0.1278, 2.3522, 139.6917),
    lat = c(37.7749, 40.730610, 51.5074, 48.8566, 35.6895),
    value = c(10, 20, 30, 40, 50)
)

# Reactive data storage for selected points
selected_data <- reactiveVal(data.frame(id = integer(), long = numeric(), lat = numeric(), value = numeric()))

ui <- fluidPage(
    useShinyjs(),
    sidebarLayout(
        sidebarPanel(
            shinyDirButton("folder_path", "Choose folder", "Please select a folder"),
            verbatimTextOutput("folder_selected"),
            actionButton("save_btn", "Save Changes"),
            actionButton("load_btn", "Load Data"),
            uiOutput("file_list")
        ),
        mainPanel(
            leafletOutput("map"),
            DTOutput("edit_table")
        )
    )
)

server <- function(input, output, session) {
    volumes <- c(Home = "~", getVolumes()())
    shinyDirChoose(input, "folder_path", roots = volumes, session = session)
    folder_reactive <- reactive({
        if (is.null(input$folder_path)) {
            return(NULL)
        }
        return(parseDirPath(volumes, input$folder_path))
    })

    output$folder_selected <- renderText({
        folder_reactive()
    })

    # Render leaflet map
    output$map <- renderLeaflet({
        leaflet(data) %>%
            addTiles() %>%
            addCircleMarkers(
                lng = ~long, lat = ~lat, layerId = ~id,
                popup = ~ paste("ID:", id, "Value:", value)
            )
    })

    # Handle map click event
    observeEvent(input$map_marker_click, {
        click <- input$map_marker_click
        selected_point <- subset(data, id == click$id)
        if (nrow(selected_point) > 0) {
            selected_data(rbind(selected_data(), selected_point))
        }
    })

    # Display selected data
    output$edit_table <- renderDT({
        datatable(selected_data(), editable = TRUE)
    })

    # Save selected data to a file
    observeEvent(input$save_btn, {
        if (!is.null(folder_reactive())) {
            file_name <- paste0("selected_data_", Sys.Date(), ".csv")
            write.csv(selected_data(), file = file.path(folder_reactive(), file_name), row.names = FALSE)
            showNotification("Data saved successfully!", type = "message")
        }
    })

    # List saved files in the selected folder
    output$file_list <- renderUI({
        req(folder_reactive())
        files <- list.files(folder_reactive(), pattern = "selected_data_.*\\.csv", full.names = FALSE)
        if (length(files) > 0) {
            selectInput("file_select", "Load existing file:", choices = files)
        }
    })

    # Load selected file
    observeEvent(input$load_btn, {
        req(folder_reactive(), input$file_select)
        file_path <- file.path(folder_reactive(), input$file_select)
        if (file.exists(file_path)) {
            new_data <- read.csv(file_path)
            selected_data(new_data)
            showNotification("Data loaded successfully!", type = "message")
        } else {
            showNotification("Selected file not found!", type = "error")
        }
    })
}

shinyApp(ui, server)
