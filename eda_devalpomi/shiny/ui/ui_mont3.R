tabpanelmont3 <- tabPanel("Rapport",   
                          layout_columns(              
                            card(
                              selectizeInput(
                                inputId = ,"selectize_choix_scenario", "Choix des scenarios",
                                choices = "test.csv",# FALSE TRUE 
                                selected = NULL,
                                multiple = TRUE,
                                options = list(plugins = "remove_button", closeAfterSelect = TRUE)            
                              )%>% tooltip(
                                bsicons::bs_icon("info-circle", title = "Scénario"),
                                tooltip_selectize_choix_scenario  
                              )),
                            card(
                              selectizeInput(
                                inputId ="selectize_choix_scenario_reference", 
                                label = "Choix du scénario de référence",
                                choices = "current",
                                selected = "current",
                                multiple = TRUE,
                                options = list(plugins = "clear_button", closeAfterSelect = TRUE))
                            )%>% tooltip(
                              bsicons::bs_icon("info-circle", title = "Scénario référence"),
                              tooltip_selectize_scenario_ref 
                            )), 
                          
                          layout_sidebar(fillable=TRUE,
                                         uiOutput("report_ui"),
                                         sidebar = sidebar(
                                           disabled(actionButton("bouton_gen_rapport", label ="Générer le rapport")),
                                           disabled(downloadButton("bouton_download_report", label = "Télécharger le rapport HTML"))))
                          
)  
