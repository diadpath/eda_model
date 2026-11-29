# this is the server part of tablepanelmont1 (resultats)



output$carte_ouvrage_actu <- renderLeaflet({
  validate(need(!any(input$selectize_bassin %in% DEVAL_ONLY_BASINS), message = MSG_DEVAL_ONLY_BASIN)) # #96
  validate(need(!is.null(layer_data), message = "waiting for initialisation"))
  m <- m_mapview_dam(
    layer. = layer_data()$dam_layer,
    dark_mode = input$dark_mode,
    dam_mode = "individual_dam_effect"
  )
  m@map
})

output$tableau_ouvrage_rank <- renderDT({
  validate(need(nrow(layer_data()$dam_layer) > 0, message = "waiting for initialisation"))
  fun_tableau_ouvrage_rank(layer_data()$resinitwithpop_gain,
                           selected_dam = NULL,
                           params. = params()
  )
})

# --- link between tableau_ouvrage_rank and carte_ouvrage_actu ---------------
# same pattern as rvdam / tableau_mortalite_ouvrage / carte_mortalite in
# server_deval1.R, but keyed on id_original (dam_layer's numeric id is only
# stable within a single render, id_original is the shared business key
# between dam_layer and resinitwithpop_gain$dam_rioss@datadam).

# reactive value holding the id_original of the currently selected dam(s)
rvdam_actu <- reactiveValues()
rvdam_actu$id_original <- vector()

# --- search field on carte_ouvrage_actu (#89) -------------------------------
# populate the search box's choices (Code ROE) whenever the basin's dam layer
# changes; server = TRUE keeps this fast even for a basin with many dams
observeEvent(layer_data(), {
  dam_layer <- layer_data()$dam_layer
  req(!is.null(dam_layer))
  choices <- setNames(dam_layer$id_original, sprintf("%s - %s", dam_layer$id_original, dam_layer$op_placename))
  updateSelectizeInput(
    session, "search_ouvrage_carte_actu",
    choices = choices, selected = character(0), server = TRUE
  )
})

# picking an ouvrage in the search field selects it, reusing the same
# highlight/pan-zoom (and table row selection) as a map or table click
observeEvent(input$search_ouvrage_carte_actu, {
  req(input$search_ouvrage_carte_actu)
  rvdam_actu$id_original <- input$search_ouvrage_carte_actu
}, ignoreInit = TRUE)

# replicate the exact filter/join/sort used by fun_tableau_ouvrage_rank()
# (R/fun_tableau_ouvrage_rank.R) so row indices line up with what DT displays
table_dam_actu <- function() {
  layer_data()$resinitwithpop_gain$dam_rioss@datadam |>
    filter(is_latest_period) |>
    left_join(
      layer_data()$resinitwithpop_gain$dam_rioss@dbeel_view_pass |>
        filter(species == params()$species) |>
        select(-all_of(c("id_original", "op_id"))),
      by = join_by(ob_id)
    ) |>
    arrange(desc(pop_gain))
}

# selecting a row in the table triggers selection of the corresponding dam on the map
observeEvent(input$tableau_ouvrage_rank_rows_selected,
  {
    row_selected <- table_dam_actu()[input$tableau_ouvrage_rank_rows_selected, ]
    rvdam_actu$id_original <- row_selected$id_original
  },
  ignoreInit = TRUE
)

# clicking a marker on the map triggers selection of the corresponding dam,
# same as clicking a row in the table (matched on id_original). m_mapview_dam
# draws the dams with addCircleMarkers (layerId = ~id), which fires
# "marker_click" with $id set to dam_layer$id.
observeEvent(input$carte_ouvrage_actu_marker_click, {
  click <- input$carte_ouvrage_actu_marker_click
  dam_layer <- layer_data()$dam_layer
  selected_row <- dam_layer[dam_layer$id == click$id, ]
  req(nrow(selected_row) > 0)
  rvdam_actu$id_original <- selected_row$id_original
})

# Style used to highlight selected dam(s) on the map
SELECTED_DAM_ACTU_COLOR <- "#FF00FF" # magenta
SELECTED_DAM_ACTU_RADIUS <- 18
SELECTED_DAM_ACTU_WEIGHT <- 5
SELECTED_DAM_ACTU_FILL_OPACITY <- 0.35

# highlight + pan/zoom the map to the selected dam(s), from either a table or
# a map click, without re-rendering the whole map (leafletProxy avoids losing
# zoom/pan and is fast since it does not touch the underlying data)
observeEvent(rvdam_actu$id_original, {
  proxy <- leafletProxy("carte_ouvrage_actu")
  proxy %>% clearGroup("selected_dam_actu")
  if (length(rvdam_actu$id_original) > 0) {
    dam_layer <- layer_data()$dam_layer
    selected_rows <- dam_layer[dam_layer$id_original %in% rvdam_actu$id_original, ]
    if (nrow(selected_rows) > 0) {
      proxy %>% addCircleMarkers(
        data = selected_rows,
        radius = SELECTED_DAM_ACTU_RADIUS,
        color = SELECTED_DAM_ACTU_COLOR,
        weight = SELECTED_DAM_ACTU_WEIGHT,
        fillColor = SELECTED_DAM_ACTU_COLOR,
        fillOpacity = SELECTED_DAM_ACTU_FILL_OPACITY,
        opacity = 1,
        group = "selected_dam_actu"
      )
      if (nrow(selected_rows) == 1) {
        coords <- sf::st_coordinates(selected_rows)[1, ]
        proxy %>% setView(lng = unname(coords["X"]), lat = unname(coords["Y"]), zoom = 11)
      } else {
        bbox <- sf::st_bbox(selected_rows)
        proxy %>% fitBounds(
          lng1 = unname(bbox["xmin"]), lat1 = unname(bbox["ymin"]),
          lng2 = unname(bbox["xmax"]), lat2 = unname(bbox["ymax"])
        )
      }
    }
  }
}, ignoreInit = TRUE)

# scroll/paginate the table to the selected dam, from either a table or a
# map click
observeEvent(rvdam_actu$id_original, {
  table_proxy <- DT::dataTableProxy("tableau_ouvrage_rank")
  if (length(rvdam_actu$id_original) == 0) {
    DT::selectRows(table_proxy, NULL)
  } else {
    row_index <- which(table_dam_actu()$id_original %in% rvdam_actu$id_original)
    if (length(row_index) > 0) {
      # selectRows() alone does not change page; jump to the right page first
      # so the row is actually visible (page length read from the table's
      # saved state, since stateSave = TRUE in fun_tableau_ouvrage_rank.R)
      page_length <- input$tableau_ouvrage_rank_state$length
      if (is.null(page_length) || page_length <= 0) page_length <- 10
      DT::selectPage(table_proxy, ceiling(row_index[1] / page_length))
      DT::selectRows(table_proxy, row_index)
      # the table container itself scrolls (fixed card height); center the
      # active row within it. A short delay lets DT finish redrawing the page
      # before we look for tr.active in the DOM.
      shinyjs::runjs(
        "setTimeout(function() {
           var el = document.querySelector('#tableau_ouvrage_rank table.dataTable tbody tr.active');
           if (el) el.scrollIntoView({block: 'center', behavior: 'smooth'});
         }, 150);"
      )
    }
  }
}, ignoreInit = TRUE)



output$value_boxes_montepomi <- renderUI({
  validate(need(!any(input$selectize_bassin %in% DEVAL_ONLY_BASINS), message = MSG_DEVAL_ONLY_BASIN)) # #96
  req(!is.null(val_mont()))
  box_density <- value_box(
    title = "GAIN DE DENSITE",
    value =  val_mont()$mean_gain_density_allzero_rounded,
    tags$p(sprintf("Densité actuelle %s  sans barrages %s", 
                   val_mont()$mean_density_actu,
                   val_mont()$mean_density_allzero)),
    full_screen = FALSE,
    showcase = bsicons::bs_icon("water"),#               
    fill = TRUE
  ) %>% 
    tooltip(bsicons::bs_icon("info-circle", title = "Calcul de densité"),
            sprintf("La densité correspond au nombre de juvéniles pour 100 m2,
                  la densité max est de %s, le gain est de %s", 
                    val_mont()$max_density_allzero,
                    val_mont()$mean_gain_density_allzero_digits
                    ))       
  
  box_production <- value_box(
    title = "POURCENTAGE PRODUCTION JUVENILES",
    value = val_mont()$pourcent_juv,
    tags$p(sprintf("Pour une production actuelle de %s", val_mont()$Njuv_actu)),
    tags$p(sprintf("sans barrages de %s",val_mont()$Njuv_allzero)),
    showcase = bsicons::bs_icon("file-earmark-bar-graph-fill"),
    fill = TRUE #,
    #theme = "bg-gradient-teal-blue"         
  ) %>% 
    tooltip(bsicons::bs_icon("info-circle", title = "Production de juvéniles"),
            "Le pourcentage de gain de juvéniles correspond au delta entre la production sans barrages et la production actuelle
            divisé par la production actuelle.")             
  
  box_passe <- value_box(
    title = "POURCENTAGE OUVRAGES AVEC PASSE",
    value = val_mont()$pourcent_passe,        
    showcase = bsicons::bs_icon("bookshelf"),
    fill = TRUE #,
    #theme = "bg-gradient-teal-orange"  
  ) %>%     tooltip(bsicons::bs_icon("info-circle", title = "Passes"),
                    "Nb d'ouvrages :",    
                    val_mont()$nb_dam,
                    "Nombre de passes : ",
                    val_mont()$nb_pass
  )              
  
  layout_columns(class = "mb-0", box_production, box_density, box_passe) #       
})


