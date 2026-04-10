tabpanelmont3 <- tabPanel(
  "Rapport",
  layout_columns(
    card(
      selectizeInput(
        inputId = , "selectize_choix_scenario_mont3", 
        label = "Choix des scenarios",
        choices = "",
        selected = NULL,
        multiple = TRUE,
        options = list(plugins = "remove_button", closeAfterSelect = TRUE)
      ) %>% tooltip(
        bsicons::bs_icon("info-circle", title = "Scénario"),
        tooltip_selectize_choix_scenario
      )
    ),
    card(
      selectizeInput(
        inputId = "selectize_choix_scenario_reference_mont3",
        label = "Choix du scénario de référence",
        choices = "current",
        selected = "current",
        multiple = TRUE,
        options = list(plugins = "clear_button", closeAfterSelect = TRUE)
      )
    ) %>% tooltip(
      bsicons::bs_icon("info-circle", title = "Scénario référence"),
      tooltip_selectize_scenario_ref
    )
  ),
  layout_sidebar(
    fillable = TRUE,
    uiOutput("report_ui"),
    sidebar = sidebar(
      disabled(actionButton("bouton_gen_rapport_mont3", label = "Générer le rapport")),
      downloadButton("bouton_download_report_mont3", label = "Télécharger le rapport HTML")
    )
  )
)
