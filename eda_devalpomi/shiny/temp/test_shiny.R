# TODO: Add comment
# 
# Author: cedricbriandgithub
###############################################################################


input <- list()
input$selectize_espece <- "sat"
input$selectize_secteur <- "Loire"
input$selectize_repartition <- "Current"
input$selectize_migration <- "Vilaine"
input$selectize_ouvrage_potentiel <- as.character(TRUE)
input$dark_mode <- "dark"
ldeval <- {
      #espece. <-"eel"; basin.<-"Loire";repartion. <-"current"; migration. <- "Vilaine"
      espece. <- input$selectize_espece
      basin. <- input$selectize_secteur
      repartition.=input$selectize_repartition
      migration.=input$selectize_migration
      model_missing.=input$selectize_ouvrage_potentiel
      shiny_deval_list[[espece.]][[basin.]][[repartition.]][[migration.]][[model_missing.]]
      #TODO filter here according to histosliders
    }
list_deval_layer <- {
          espece. <- input$selectize_espece
          basin. <- input$selectize_secteur
          repartition.=input$selectize_repartition
          migration.=input$selectize_migration
          model_missing.=input$selectize_ouvrage_potentiel
          get_mortouvrage_layer(
              ldeval_origin=shiny_deval_list,
              espece.,
              basin.,
              repartition.,
              migration.,
              model_missing.)
          #TODO filter here according to histosliders
}  

vals <- summarize_devalpomi(ldeval,species="eel")
ldeval_origin <- shiny_deval_list  
ldeval_layer <- list_deval_layer

rvdam <-list()
espece.= "eel"; basin.="Loire"; repartition.="Current";	migration.="Vilaine";	model_missing.="FALSE"
ldeval <- shiny_deval_list[[espece.]][[basin.]][[repartition.]][[migration.]][[model_missing.]]
tablemortalityturbine <- ldeval$tablemortalityturbine
#tablemortalityturbine[grep("Poutès",tablemortalityturbine$hpp_name),] # 57831276-a446-4877-9337-e12be6049920
selected_dam <- "57831276-a446-4877-9337-e12be6049920"
rvdam$op_id_pere <- "57831276-a446-4877-9337-e12be6049920"

funplotly_flow(ldeval_origin, op_id. = rvdam$op_id_pere, espece ="eel")
funplotly_flowmortality(ldeval, op_id.= rvdam$op_id_pere, migration. = input$selectize_migration, espece. = input$selectize_espece)
funplotly_sizeeel(ldeval_origin  , op_id. = rvdam$op_id_pere)
funplotly_sexeel(ldeval_origin, op_id.=rvdam$op_id_pere)