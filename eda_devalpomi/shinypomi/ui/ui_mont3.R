tabpanelmont3 <- tabPanel(
  "Rapport",
  layout_sidebar(
    fillable = TRUE,
    uiOutput("report_ui"),
    sidebar = sidebar(
      selectizeInput(
        inputId = "selectize_choix_scenario_reference_mont3",
        label = "Choix du scénario de référence",
        choices = "current",
        selected = "current",
        multiple = FALSE,
        options = list(
          plugins = "remove_button",
          closeAfterSelect = TRUE,
          dropdownParent = "body"
        )
      ) %>% tooltip(
        bsicons::bs_icon("info-circle", title = "Scénario référence"),
        tooltip_selectize_scenario_ref
      ),
      selectizeInput(
        inputId = "selectize_choix_scenario_mont3", 
        label = "Choix des scenarios",
        choices = "",
        selected = NULL,
        multiple = TRUE,
        options = list(
          plugins = "remove_button",
          closeAfterSelect = TRUE,
          dropdownParent = "body"
        )
      ) %>% tooltip(
        bsicons::bs_icon("info-circle", title = "Scénario"),
        tooltip_selectize_choix_scenario
      ),
      disabled(actionButton("bouton_gen_rapport_mont3", label = "Générer le rapport")),
      downloadButton("bouton_download_report_mont3", label = "Télécharger le rapport HTML")
    )
  )
)
