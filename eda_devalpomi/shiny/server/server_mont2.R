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

# reactive to changes in dam_layer
output$carte_ouvrage_select <- renderLeaflet({
  if(!is.null(dam_layer())){
  m_mapview_dam(dam_layer(),
                dark_mode = input$dark_mode
  )@map
  }
})

# Handle carte_ouvrage_select click event
observeEvent(input$carte_ouvrage_select_marker_click, {
  click <- input$carte_ouvrage_select_marker_click
  selected_point <- subset(
    dam_data()[, c("id", "id_original", "op_placename", "po_obstruction_height", "po_presence_pass")],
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
                     "size"=NA)[0,]
)



# Display selected data 
output$tableau_ouvrage_select <- renderDT({
  datatable(
    data = selected_dam(),
    editable = TRUE,
    selection = list(target = "column", disable = list(columns = c(1, 2, 3)))
  )},
  server = TRUE
)

# Observe the tableau_ouvrage_select_edit and modify the select_dam reactive table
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
      dam_data()[0, ]
    ))
    showNotification("Tableau nettoyé!", type = "message")
  }
)


observeEvent(input$button_mont2_calcul,
             { 

               validate(need(nrow(selected_dam())>0, "Une sélection des ouvrages par click sur la carte ou chargement d'un scénario est nécessaire"))
               req(finished_subasin_load()) # Attend que le chargement du sous-bassin soit terminé
              # Uses m_calculate_scenario, a different version from m_calculate_scenario_zero which only calculates the scenario with changes in current dams.
              #  (i.e. unlike in m_calculate_scenario_zero which calculates current scenario and pristine scenario )
              #  # there is a reactive issue there, predreact needs to be that of subbasin
               predscenario <- m_calculate_scenario(dam_rios = dam_rios, 
                                               predlist = predreact(),  
                                               params= isolate(params()), 
                                               status, 
                                               tab_scenario = selected_dam())
               #  A list with predallzero, predactu and predscenario
               #  Layer data is calculated with resinit so dam_layer will be created using resinit
               predreact(predscenario) # replace the reactive dataset with the current scenario
               layer_data <- m_create_layer_data(.result_per_dam = result_per_dam,
                                                 .dam_rios_shp = dam_rios_shp,
                                                 .params = isolate(params()),
                                                 pred = predscenario)
               vals <- m_calculate_values_for_box(predactu = predscenario$pred$predactu,
                                                   predscenario = predscenario$pred$predscenario,
                                                  dam_layer = dam_layer())
               browser()
               if (vals$mean_gain_density_digits == 0) warnings("there is no difference between current scenario and this one ...")
               list_scenario_temp <- list_scenario() # the initial values are filled in server_mont1 otherwise each scenario tested adds a new one
               # check here that the ba
               numero_scenario <- as.numeric(gsub("scenario_","",names(list_scenario_temp)[length(names(list_scenario_temp))]))+1 #just adds 1
               # creation d'une liste reactive list_scenario avec les resultats du scenariocurrent, ceux du pristine
               # on y rajoute par itération les noms des scénarios testés, la liste contient aussi la densité actuelle
               # et la densité
               # .... 

               list_scenario_temp[[paste0("scenario_", numero_scenario)]] <-
                                   list(name =      input$input_table_name,
                                                    pred = predscenario$pred,predscenario, 
                                                    density = vals$mean_density_scenario, 
                                                    pred_n = vals$Njuv_scenario)
               # Put it back in the reactive variable.
               list_scenario(list_scenario_temp)
               
               output$carte_bassin_gain <-  renderLeaflet({ 
                 m_mapview(
                   predictions=predscenario$pred$predscenario %>%
                     left_join(predscenario$resinit$dataset |> select(idsegment, presencesaumon), by=join_by(idsegment)) |>
                     filter(presencesaumon!=0),
                   rivermap = rn ,
                   modele = input$select_prod_type_mont2,
                   dark_mode = input$dark_mode)@map 
               })
               
               
               output$plotly_gain <- renderPlotly({
                 scenario <- data.frame(
                   name = sapply(list_scenario(), function(X)X$name),
                   density = sapply(list_scenario(), function(X)X$density),
                   number =  sapply(list_scenario(), function(X)X$pred_n))
                 plotly_base(scenario, ggplot=FALSE, dark_mode=input$dark_mode) 
               })
            
             })


# TODO change the output when the input$select_prod_typemont2 is triggered
#observeEvent()
               
               
