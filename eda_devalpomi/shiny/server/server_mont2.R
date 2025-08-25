# this is the server part of tablepanelmont2 (scenarios)


# this should be the folder loaded in global.R currently shiny/data/shinydata
# from this folder shiny/data/shinydata/Vilaine
# should be created 
if (!dir.exists(folder_save_root)) stop(sprintf("dir %s% n'est pas crée"))

# print the folder name below the input
output$textoutput_folder_name <- renderText({
      input$input_folder_name
    }) 

observeEvent(
    eventExpr = input$input_folder_name,
    handlerExpr = {
      if (! file.exists(file.path(folder_save_root, input$input_folder_name)))
      dir.create(file.path(folder_save_root, input$input_folder_name), showWarnings = FALSE)            
    }
)



# reactive, loads the file in folder_save_root
files_mont2 <- reactive({
      input$save_btn_mont2
      return(list.files(file.path(folder_save_root, input$input_folder_name),
              pattern = "*\\.csv",
              full.names = FALSE
          ))      
    })


# print the table name below the input
output$textoutput_table_name <- renderText({
      file_name <- paste0(input$input_table_name, ".csv")
      file_name
    }) 



# Map for selection
output$carte_ouvrage_select <- renderLeaflet({
      m_mapview_dam(layer,
          dark_mode = input$dark_mode
      )@map
    })

# Handle carte_ouvrage_select click event
observeEvent(input$carte_ouvrage_select_marker_click, {
      click <- input$carte_ouvrage_select_marker_click
      selected_point <- subset(
          dam_data[, c("id", "id_original", "op_placename", "po_obstruction_height", "po_presence_pass")],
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

# create a reactive variable which is a table with the structure of dam_data
selected_dam <- reactiveVal(
 value = data.frame("id"=NA,
                      "id_original"=NA,
                      "op_placename"=NA,
                      "po_obstruction_height"=NA,
                      "po_presence_pass"=NA,
                      "size"=NA)[0,])
  
  

# Display selected data (
output$tableau_ouvrage_select <- renderDT(
    datatable(
        data = selected_dam(),
        editable = TRUE,
        selection = list(target = "column", disable = list(columns = c(1, 2, 3)))
    ),
    server = TRUE
)

# Observe the tableau_ouvrage_select edition and modify the select_dam reactive table
# EditData Edit a data object using the information from the editor in a DataTable
# info is obtained from input$tableId_cell_edit from Shiny, and is a data frame
# containing columns row, col, and value
observeEvent(input$tableau_ouvrage_select_cell_edit, {
      selected_dam(
          editData(
              data = selected_dam(),
              info = input$tableau_ouvrage_select_cell_edit, 
              proxy = "tableau_ouvrage_select"
          )
      )
    })


# Save selected dam to a file
observeEvent(input$save_btn_mont2, {
      if (input$input_table_name == "" | input$input_folder_name == "") {
        showNotification("Il faut sélectionner le dossier et le fichier",
            type = "error"
        )
      } else {
        file_path <- paste0(file.path(folder_save_root, input$input_folder_name,input$input_table_name), ".csv")
        write.csv(selected_dam(),
            file = file_path,
            row.names = FALSE
        )
        showNotification("Enregistrement réussi!", type = "message")
      }
    })

# List saved files in the selected folder
observe({
      if (length(files_mont2()) > 0) {
        updateSelectInput(session, "input_load_file_mont2",
            label = "Chargement du fichier:",
            choices = files_mont2(),
            selected = tail(files_mont2(), 1)
        )
      }
    }) # end observe


# Load selected file
observeEvent(
    input$load_btn_mont2,  
    {  
      if ( input$input_folder_name == "") {
        showNotification("Il faut sélectionner le folder",
            type = "error"
        )
      } else {
        file_path <- file.path(folder_save_root,  input$input_folder_name, input$input_load_file_mont2)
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

# Clears the table when clicking on clear_tableau_ouvrage_select button
observeEvent(
    eventExpr = {
    input$clear_tableau_ouvrage_select
    },
    handlerExpr = {
      selected_dam(data.frame(
              dam_data[0, ]
          ))
      showNotification("Tableau nettoyé!", type = "message")
    }
)


