# Mapping from input id name to updating input function
input_discrete_vars <- list(
  selectize_espece = updateSelectInput,
  # selectize_secteur = updateSelectInput,
  selectize_migration = updateSelectInput,
  selectize_repartition = updateSelectInput,
  selectize_ouvrages_potentiels = updateSelectInput
)

# Set migration according to selectize espece (already in server mont1)
# observeEvent(input$selectize_espece, ignoreInit = TRUE, ignoreNULL = FALSE, {
#   if (input$selectize_espece == "sat")
#     updateSelectInput(inputId="selectize_migration", selected ="Constant (salmo)")
#   if (input$selectize_espece == "eel" & input$selectize_migration == "Constant (salmo)")
#     updateSelectInput(inputId="selectize_migration", selected ="Vilaine")
# })

# Set up a listener for each discrete that will filter the values to the right list
# and update the sliders with update_histoslider
lapply(names(input_discrete_vars), function(var) {
  # We don't want updates to other variables to then
  # cause an update to this variable
  do_update <- reactiveVal(TRUE)
  # e.g observeEvent(selectize_espece, ...)
  observeEvent(input[[var]], ignoreInit = TRUE, ignoreNULL = FALSE, {
    if (var == "selectize_migration" & input$selectize_espece == "sat" & input$selectize_migration != "Constant (salmo)") {
      #updateSelectInput(session=session, inputId="selectize_migration", selected ="Constant (salmo)")
      return()
    }
    if (var == "selectize_migration" & input$selectize_espece == "eel" & input$selectize_migration == "Constant (salmo)") {
      # updateSelectInput(session = session, inputId="selectize_migration", selected ="Vilaine")
      return()
    }
    if (!do_update()) return()
    do_update(FALSE) # while this is running the state of do_update is FALSE
    on.exit(do_update(TRUE), add = TRUE) 
    rvdam$op_id_pere <- vector()
    ldeval <- d_filter_select_input(input,ldeval_origin = shiny_deval_list)
    # restrict dataset d
    if (is.null(ldeval)) return()
    d <- ldeval$tablemortalitydam[d_filter_index(ldeval$tablemortalitydam, input), ] 
    
  })
})

# reset button 
# TO TEST
# output$devalpomi_reset <- renderUI({
#   actionButton("reset", "Reset")
# })

# observeEvent(input$devalpomi_reset, {
#   updateSelectInput(
#     session,
#     inputId = "selectize_espece",
#     choices = CHOICES$espece
#   )
#   #        updateSelectInput(
#   #            inputId = "selectize_secteur",
#   #            choices = CHOICES$secteur
#   #        )
#   updateSelectInput(
#     session,
#     inputId = "selectize_migration",
#     choices = CHOICES$migration
#   )
#   updateSelectInput(
#     session,
#     inputId = "selectize_repartition",
#     choices = CHOICES$repartition
#   )
#   updateSelectInput(
#     session,
#     inputId = "selectize_ouvrages_potentiels",
#     choices = CHOICES$ouvrage_potentiel
#   )
# })

# Load data corresponding to selection

list_deval <- reactive({
  validate(need(!is.null(input$selectize_espece), message = "wait selectize null"))
  if (input$selectize_espece == "sat") {
    validate(need(input$selectize_espece == "sat" & input$selectize_migration == "Constant (salmo)",
      message = "wait"
    ))
  }
  if (input$selectize_espece == "eel") {
    validate(need(input$selectize_espece == "eel" & input$selectize_migration != "Constant (salmo)",
      message = "wait"
    ))
  }
  
  ldeval <- d_filter_select_input(input,ldeval_origin = shiny_deval_list)
  # restrict dataset according to histosilders
  # TODO
  #ldeval$tablemortalitydam <- ldeval$tablemortalitydam[d_filter_index(ldeval$tablemortalitydam, names(input_numeric_vars)), ]
  validate(need(!is.null(ldeval), message = "combinaison impossible"))
  ldeval
  
})  

list_deval_layer <- reactive({
  validate(need(!is.null(input$selectize_espece), message = "wait selectize null"))
  if (input$selectize_espece == "sat" ) {
    validate(need(input$selectize_espece == "sat" & input$selectize_migration == "Constant (salmo)", 
                  message = "wait"))
  }
  if (input$selectize_espece == "eel") {
    validate(need(
      input$selectize_espece == "eel" & (input$selectize_migration == "Vilaine" |
        input$selectize_migration == "Elorn" |
        input$selectize_migration == "Touques" |
        input$selectize_migration == "Loire"),
      message = "wait"
    ))
  }
  ldevallayer <- d_get_mortdam_layer(
    ldeval_origin = shiny_deval_list,
    espece. = input$selectize_espece,
    basin. = "Loire-Bretagne",
    repartition. = input$selectize_repartition,
    migration. = input$selectize_migration,
    model_missing. = input$selectize_ouvrages_potentiels)
  ldevallayer$mortouvrage_layer <- ldevallayer$mortouvrage_layer[d_filter_index(ldevallayer$mortouvrage_layer, input), ]
  ldevallayer
}) 

summary_vals <- reactive({   
  summarize_devalpomi(list_deval(), species = input$selectize_espece)
})

output$value_boxes <- renderUI({
  vals <- summary_vals() # a list
  box_mortalite_bassin <- value_box(
    title = "MORTALITE BASSIN",
    value = format(vals$"Ndagger(sumnbmort)", big.mark = " "), #withMathJax(paste0("$$N\\dagger",format(vals$"Ndagger(sumnbmort)", big.mark = "~"),"$$")),
    tags$p(paste0(switch(input$selectize_espece,
                         "eel" = "Anguilles argentées ",
                         "sat" = "Smolts "), 
                  switch(input$selectize_espece,
                         "eel" = "mortes",
                         "sat" = "morts"))),
    full_screen = FALSE,
    showcase = bsicons::bs_icon("sign-intersection-y"),
    #                showcase = plot_ly(data = list_deval()$data, x=~mort_rate, type="histogram",color = I("white"), span = I(1),
    #                         alpha = 0.2)%>%
    #                    config(displayModeBar = F) %>%
    #                    htmlwidgets::onRender(
    #                        "function(el) {
    #                            var ro = new ResizeObserver(function() {
    #                            var visible = el.offsetHeight > 200;
    #                            Plotly.relayout(el, {'xaxis.visible': visible});
    #                            });
    #                            ro.observe(el);
    #                            }"
    #                      ),
    #theme = "bg-gradient-yellow-teal",
    fill = TRUE
  ) %>% 
    tooltip(bsicons::bs_icon("info-circle", title = "Pourcentage de mortalite du bassin"),
            "Pourcentage de mortalité du bassin ",
            withMathJax(sprintf("$$T\\dagger=\\frac{N\\dagger}{N}=%s$$",vals$T_dagger)))
  
  
  box_mortalite_ouvrage <- value_box(
    title = "TAUX MORTALITE MOYEN",
    value = sprintf("%.2f", vals$mean_tau),
    # value=withMathJax(sprintf("$$\\tau~%.0f$$", vals$mean_tau)),
    tags$p("Au droit des ouvrages"),
    showcase = bsicons::bs_icon("hypnotize"),
    fill = TRUE # ,
    # theme = "bg-gradient-teal-blue"
  ) %>%
    tooltip(
      bsicons::bs_icon("info-circle", title = "Taux de mortalite moyen"),
      "Taux de mortalité moyen \n",
      "Sur les parcours aval :",
      # withMathJax(sprintf("$$\\text{Parcours aval }\\bar{\\tau_{\\zeta}}~%s$$",vals$mean_tau_zetta)),
      # withMathJax(sprintf("$$\\bar{\\tau_{\\zeta}}~%s$$",vals$mean_tau_zetta)),
      sprintf("%s", vals$mean_tau_zetta),
      "En amont des premiers ouvrages : ",
      withMathJax(sprintf("$$\\bar{\\tau_{\\zeta_{up}}}~%s $$", vals$mean_tau_zetta_up))
    )
  box_production <- value_box(
    title = "PRODUCTION DU BASSIN",
    value = format(vals$N, big.mark = " "),
    tags$p(switch(input$selectize_espece,"eel" = "Anguilles argentées ","sat" = "Smolts ")),        
    showcase = bsicons::bs_icon("water"),
    fill = TRUE #,
    #theme = "bg-gradient-teal-orange"  
  ) %>% 
    tooltip(bsicons::bs_icon("info-circle", title = "Production aval"),
            sprintf("Avec %.0f%% produits en aval des premiers ouvrages",vals$Ndown))        
  layout_columns(class = "mb-0", box_mortalite_bassin, box_mortalite_ouvrage, box_production) #
}) 
# here list_deval will always be the same, there is no side effect of using summary_vals() so this avoid unnecessary computation
#bindCache(list_deval(), input$dark_mode)
output$plotlyeelmig <- renderPlotly({
  # Without req, when the app first starts, input$species might still be NULL (or empty), 
  # and code that depends on it can fail. 
  req(input$selectize_migration)
  g <- ggplot(mf, aes(Q, Percentage, fill = loc)) +
    geom_line(aes(color = loc)) +
    geom_point(aes(color = loc)) +
    geom_col(alpha = 0.5, data = subset(mf, loc == input$selectize_migration), show.legend = FALSE) +
    scale_colour_manual(values = c(I(PRIMARY), I(SECONDARY), I(DANGER), I(WARNING))) +
    scale_fill_manual(values = c(I(PRIMARY), I(SECONDARY), I(DANGER), I(WARNING)))
  if (input$dark_mode == "light") {
    g <- g + theme_light()
    } else {
     g <-  g +
        theme_dark() +
        theme(
          plot.background = element_rect(fill = "black", colour = NA),
          panel.background = element_rect(fill = "black", colour = NA),
          panel.grid = element_line(colour = "grey30"),
          
          text = element_text(colour = "white"),
          axis.text = element_text(colour = "white"),
          axis.title = element_text(colour = "white"),
          
          legend.text = element_text(colour = "white"),
          legend.title = element_text(colour = "white"),
          
          legend.background = element_rect(fill = "black", colour = NA),
          legend.box.background = element_rect(fill = "black", colour = NA),
          legend.key = element_rect(fill = "black", colour = NA)
        )
    #   dark_theme_gray() incompatibility with ggplot 2 see #49
    }
  plotly_base(g, ggplot = TRUE, dark_mode = input$dark_mode)
})

output$carte_mortalite <- renderLeaflet({
  validate(need(!is.null(input$selectize_espece), message = "wait selectize null"))
  
  if (input$selectize_espece == "eel") {
    validate(need(
      input$selectize_espece == "eel" & (input$selectize_migration == "Vilaine" |
        input$selectize_migration == "Elorn" |
        input$selectize_migration == "Touques" |
        input$selectize_migration == "Loire"),
      message = "Les calculs sont effectués d'octobre à avril pour l'anguille, choisir l'un des scénaris Vilaine, Touques, Loire ou Elorn"
    ))
  }
  if (input$selectize_espece == "sat") {
    validate(need(input$selectize_espece == "sat" & 
                    input$selectize_migration == "Constant (salmo)" &
                    input$selectize_repartition %in% c("Current", "Pristine"),
      message = "Les calculs sont effectués de mars à mai pour le Saumon, choisir migration  = Constant (salmo)"
    ))
    validate(need(input$selectize_espece == "sat" & 
                    input$selectize_repartition != "Transport",
                  message = "Le scenario transport n'est pas disponible pour le Saumon"
    ))
  }
  shinybusy::show_modal_spinner(spin = "flower", text = "loading map")
  m <- d_mapview(
    ldeval_layer = list_deval_layer(),
    dark_mode = input$dark_mode,
    ouvrages_potentiels = input$selectize_ouvrages_potentiels
  )
  shinybusy::remove_modal_spinner()
  m@map
}) # %>%
# bindCache(list_deval_layer(), input$dark_mode)

# reactive part on leaflet

## reactive values for dam rvdam
rvdam <- reactiveValues()
rvdam$op_id_pere <- vector()

# selecting values in table, will trigger selection of one dam

observeEvent(input$tableau_mortalite_ouvrage_rows_selected,
  {
    mortouvrage_layer <- list_deval_layer()$mortouvrage_layer

    mortouvrage_layer <- mortouvrage_layer %>%
      filter(!is.na(mort_rate)) %>%
      arrange(desc(potential_nb_killed))

    row_selected <- mortouvrage_layer[input$tableau_mortalite_ouvrage_rows_selected, ]
    rvdam$op_id_pere <- row_selected$op_id
    # accordion_panel_close(id= "accordion_devalpomi",values="accordion_panel_resume")
    # accordion_panel_open(id= "accordion_devalpomi", values="accordion_panel_ouvrage")
  },
  ignoreInit = TRUE
) # no bindCache for an observer

# selecting a marker on the map triggers selection of the parent dam,
# same as clicking a row in the table (matched on op_id, the parent id).
# mapview draws the mortality markers as circles (addCircles), which fire
# "shape_click" not "marker_click", and $id is the shared layer name, not a
# per-marker id — so we match on click coordinates (lat/lng) instead, taking
# the nearest dam.
observeEvent(input$carte_mortalite_shape_click, {
  click <- input$carte_mortalite_shape_click
  req(click$lat, click$lng)
  mortouvrage_layer <- list_deval_layer()$mortouvrage_layer
  coords <- sf::st_coordinates(mortouvrage_layer)
  dist2 <- (coords[, "X"] - click$lng)^2 + (coords[, "Y"] - click$lat)^2
  nearest <- which.min(dist2)
  req(length(nearest) > 0)
  rvdam$op_id_pere <- mortouvrage_layer$op_id[nearest]
})

# Style used to highlight selected dam(s) on the map
SELECTED_DAM_COLOR <- "#FF00FF" # magenta
SELECTED_DAM_RADIUS <- 18
SELECTED_DAM_WEIGHT <- 5
SELECTED_DAM_FILL_OPACITY <- 0.35

# highlight + pan/zoom the map to the selected dam(s), from either a table or
# a map click, without re-rendering the whole map (leafletProxy avoids losing
# zoom/pan and is fast since it does not touch the underlying data)
observeEvent(rvdam$op_id_pere, {
  proxy <- leafletProxy("carte_mortalite")
  proxy %>% clearGroup("selected_dam")
  if (length(rvdam$op_id_pere) > 0) {
    mortouvrage_layer <- list_deval_layer()$mortouvrage_layer
    selected_rows <- mortouvrage_layer[mortouvrage_layer$op_id %in% rvdam$op_id_pere, ]
    if (nrow(selected_rows) > 0) {
      proxy %>% addCircleMarkers(
        data = selected_rows,
        radius = SELECTED_DAM_RADIUS,
        color = SELECTED_DAM_COLOR,
        weight = SELECTED_DAM_WEIGHT,
        fillColor = SELECTED_DAM_COLOR,
        fillOpacity = SELECTED_DAM_FILL_OPACITY,
        opacity = 1,
        group = "selected_dam"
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
# map click — same filter+sort as fun_tableau_mortalite_ouvrage() (d_table.R)
# so the row index lines up with what DT displays client-side.
observeEvent(rvdam$op_id_pere, {
  table_proxy <- DT::dataTableProxy("tableau_mortalite_ouvrage")
  if (length(rvdam$op_id_pere) == 0) {
    DT::selectRows(table_proxy, NULL)
  } else {
    mortouvrage_layer <- list_deval_layer()$mortouvrage_layer %>%
      filter(!is.na(mort_rate)) %>%
      arrange(desc(potential_nb_killed))
    row_index <- which(mortouvrage_layer$op_id %in% rvdam$op_id_pere)
    if (length(row_index) > 0) {
      # selectRows() alone does not change page; jump to the right page first
      # so the row is actually visible (page length read from the table's
      # saved state, since stateSave = TRUE in d_table.R; default DT length is 10)
      page_length <- input$tableau_mortalite_ouvrage_state$length
      if (is.null(page_length) || page_length <= 0) page_length <- 10
      DT::selectPage(table_proxy, ceiling(row_index[1] / page_length))
      DT::selectRows(table_proxy, row_index)
      # the table container itself scrolls (fixed card height); center the
      # active row within it. A short delay lets DT finish redrawing the page
      # before we look for tr.active in the DOM.
      shinyjs::runjs(
        "setTimeout(function() {
           var el = document.querySelector('#tableau_mortalite_ouvrage table.dataTable tbody tr.active');
           if (el) el.scrollIntoView({block: 'center', behavior: 'smooth'});
         }, 150);"
      )
    }
  }
}, ignoreInit = TRUE)

observe(
  output$tableau_mortalite_ouvrage <- renderDataTable({
    validate(need(!is.null(input$selectize_espece), message = "wait selectize null"))
    if (input$selectize_espece == "eel") {
      validate(need(
        input$selectize_espece == "eel" & (input$selectize_migration == "Vilaine" |
                                             input$selectize_migration == "Elorn" |
                                             input$selectize_migration == "Touques"|
                                             input$selectize_migration == "Loire"),
        message = "Migration Salmo impossible pour l'anguille"
      ))
    }
    if (input$selectize_espece == "sat") {
      validate(need(input$selectize_espece == "sat" & input$selectize_migration == "Constant (salmo)",
                    message = "!"
      ))
    }
    
    shinybusy::show_modal_spinner(spin = "flower", text = "loading table")
    # selected_dam is intentionally NOT read here (and so is not a reactive
    # dependency of this render): highlighting/scrolling to the selected dam
    # is handled via DT::dataTableProxy (selectRows/selectPage) below instead,
    # so that selecting a dam does not force a full table rebuild (which used
    # to reset the page and fight with selectPage()).
    dt <- fun_tableau_mortalite_ouvrage(
      ldeval_layer = list_deval_layer(),
      selected_dam = NULL,
      espece = input$selectize_espece,
      basin = input$selectize_basin,
      repartition = input$selectize_repartition,
      migration = input$selectize_migration,
      model_missing = input$selectize_ouvrages_potentiels
    )
    shinybusy::remove_modal_spinner()
    return(dt)
  }, server = FALSE)

) #%>% bindCache(list_deval_layer(), input$dark_mode)

output$plotlyflow <- renderPlotly({
  validate(need(length(rvdam$op_id_pere) > 0, "click on a dam"))
  funplotly_flow(
    input = input,
    ldeval = list_deval(),
    ldeval_origin = shiny_deval_list,
    op_id. = rvdam$op_id_pere,
    dark_mode = input$dark_mode
  )
}) # %>%    bindCache(list_deval(), input$dark_mode, rvdam)

output$plotlyquantileflowmortality <- renderPlotly({
  validate(need(length(rvdam$op_id_pere) > 0, "click on a dam"))
  funplotly_flowmortality(
    ldeval = list_deval(),
    op_id. = rvdam$op_id_pere,
    migration. = input$selectize_migration,
    espece. = input$selectize_espece,
    dark_mode = input$dark_mode,
    mf = mf
  )
}) # %>%   bindCache(list_deval(), input$dark_mode, rvdam)

output$plotlysizeeel <- renderPlotly({
  validate(need(length(rvdam$op_id_pere) > 0, "click on a dam"))
  validate(need(input$selectize_espece == "eel", message = "Size constant for Salmon, 0.15 in Britany, 0.18 in the Loire"))

  funplotly_size(input,
    ldeval_origin = shiny_deval_list,
    op_id. = rvdam$op_id_pere,
    dark_mode = input$dark_mode,
    species = input$selectize_espece
  )
  # check because this function returns a ggplot
}) # %>%  bindCache(input$dark_mode, rvdam)

output$plotlysexeel <- renderPlotly({
  validate(need(length(rvdam$op_id_pere) > 0, "click on a dam"))
  validate(need(input$selectize_espece == "eel", message = "Salmon smolts are juveniles"))
  funplotly_sexeel(input,
    ldeval_origin = shiny_deval_list,
    op_id. = rvdam$op_id_pere,
    dark_mode = input$dark_mode
  )
  # check because this function returns a ggplot
}) # %>%   bindCache(input$dark_mode, rvdam)


output$calculationcodetable <- renderDataTable({
  dark_mode <- input$dark_mode # to trigger change in color
  DT::datatable(calculation_code_table,
    rownames = FALSE,
    extensions = "AutoFill",
    style = "bootstrap"
  )
})

output$turbinetable <- renderDataTable({
  validate(need(length(rvdam$op_id_pere) > 0, "click on a dam"))
  dark_mode <- input$dark_mode # to trigger cha
  turbinetable(ldeval = list_deval(), selected_dam = rvdam$op_id_pere)
}) #### %>%bindCache(list_deval())  # Cannot call `bindCache()` on this object because it is marked as not cacheable.

output$stationhydroreference <- renderUI({
  validate(need(length(rvdam$op_id_pere) > 0, "click on a dam"))
  tt <- d_getdamorigin(input, ldeval_origin = shiny_deval_list, op_id. = rvdam$op_id_pere)
  fluidPage(
    div("Flow extrapolation", style = paste("color:", switch(input$dark_mode,
      "light" = I(PRIMARY),
      "dark" = "white"
    ), ";font-size: 28px;"), align = "center"),
    br(),
    HTML(
      paste(
        "<div style = 'background-color: ", switch(input$dark_mode,
          "light" = "#e5e5e5",
          "dark" = "#1a1a1a"
        ), "; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
        paste(
          "<p align='left'><li>", "Hydro station reference : <strong>", tt$code_hydro_station, "</strong></li><br>",
          "<li>", "at idsegment<strong>", tt$station_idsegment, "</strong></li><br>",
          "<li>", "The value has been extrapolated to idsegment<strong>", tt$idsegment, "</strong></li><br>",
          "<li>", "using", tt$idsegment_source_flow, "as flow source :<strong>", tt$idsegment_q50, "</strong></li><br>",
          # "Corresponding to a basin surface of ", tt$idsegment_surfacebvm2/10^6, " millions m2 "<br>",
          "<li>", "The station Q50 (October to April) is <strong>", tt$station_q50, "m<sup>3</sup>/s</strong></li><br>",
          "<li>", "The extrapolated Q50 for the idsegment is <strong>", round(tt$segment_q_1004_50, 2), "m<sup>3</sup>/s</strong></li></p>",
          "</div>"
        )
      )
    )
  )
}) # %>%
# bindCache(list_deval(), rvdam)


output$htmltrashrack <- renderUI({
  validate(need(length(rvdam$op_id_pere) > 0, "click on a dam"))
  op_id_pere <- rvdam$op_id_pere
  thishpp <- d_getdamorigin(input, ldeval_origin = shiny_deval_list, op_id. = rvdam$op_id_pere)
  downstream_mitigation_measure <- thishpp$mitigation_measure_no_id
  downstream_mitigation_measure <- dplyr::recode(downstream_mitigation_measure,
    `282` = "water intake",
    `283` = "Fish friendly turbine",
    `284` = "Fish adapted Management"
  )

  fluidPage(
    div("Downstream migration information", style = paste("color:", switch(input$dark_mode,
      "light" = I(PRIMARY),
      "dark" = "white"
    ), ";font-size: 28px;"), align = "center"),
    br(),
    fluidRow(
      HTML(
        "<div style = 'background-color: ", switch(input$dark_mode,
          "light" = "#e5e5e5",
          "dark" = "#1a1a1a"
        ), "; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
        paste(
          "<p align='left'><li>", "HPP:<strong>", stringi::stri_trans_general(thishpp$hpp_name, "latin-ascii"), "</strong></li><br>",
          "<li>", "Code:<strong>", thishpp$hpp_id_original, "</strong></li><br>",
          "<li>", "Downstream migration presence bypass:<strong>", thishpp$hpp_presence_bypass, "</strong></li><br>",
          "<li>", "Downstream migration presence bar rack:<strong>", thishpp$hpp_presence_of_bar_rack, "</strong></li><br>",
          "<li>", "Bar rack space:<strong>", thishpp$hpp_bar_rack_space, "</strong></li><br>",
          "<li>", "Surface bar rack:<strong>", thishpp$hpp_surface_bar_rack, "</strong></li><br>",
          "<li>", "Inclination bar rack:<strong>", thishpp$hpp_inclination_bar_rack, "</strong></li><br>",
          "<li>", "Presence bypass on bar rack:<strong>", thishpp$hpp_presence_bypass_trashrack, "</strong></li><br>",
          "<li>", "Number of bypass on bar rack:<strong>", thishpp$hpp_nb_trashrack_bypass, "</strong></li><br>",
          "<li>", "Total flow in the bypass:<strong>", thishpp$hpp_total_flow_bypass, "</strong></li><br>"
        )
      )
    ), br(),
    fluidRow(
      div("Downstream migration", style = "color:", style = paste("color:", switch(input$dark_mode,
        "light" = I(PRIMARY),
        "dark" = "white"
      ), ";font-size: 28px;"), align = "center"),
      br(),
      HTML(
        "<div style = 'background-color: ", switch(input$dark_mode,
          "light" = "#e5e5e5",
          "dark" = "#1a1a1a"
        ), "; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
        paste(
          "<li>", "Water depth downstream:", "<strong>", thishpp$po_downs_water_depth, "</strong></li><br>",
          "<li>", "Dam Height:", "<strong>", thishpp$po_obstruction_height, "m</strong></li><br>",
          "<li>", "Mitigation measure for downstream migration:", "<strong>", downstream_mitigation_measure, "</strong></li><br>",
          "</div>"
        )
      )
    )
  )
}) # %>%
# bindCache(list_deval(), rvdam)

output$htmldam <- renderUI({
  op_id_pere <- rvdam$op_id_pere
  thishpp <- d_getdamorigin(input, ldeval_origin = shiny_deval_list, op_id. = op_id_pere)
  # barrages attachés à cet ouvrage, il peut y en avoir plusieurs
  # dams <- shiny_deval_list[[input$selectize_espece]][[input$selectize_secteur]][["datadam"]]
  dams <- shiny_deval_list[[input$selectize_espece]][["Loire-Bretagne"]][["datadam"]]
  # dam attached to this dam
  op_list <- op_id_pere
  l0 <- 0
  l <- length(op_list)
  while (l > l0) {
    l0 <- length(op_list)
    # we take father dam in dam tables (not only HPP)
    op_list <- c(op_list, dams$op_id[dams$op_op_id %in% op_list & !is.na(dams$op_op_id)])
    op_list <- unique(op_list)
    l <- length(op_list)
  }
  ouvrages_fils <- shiny_deval_list[[input$selectize_espece]][["Loire-Bretagne"]][["tablehppdbeel"]] %>%
    filter(op_op_id == op_id_pere)
  op_list <- op_list[op_list != op_id_pere]
  op_list <- op_list[op_list != ouvrages_fils$op_id]
  # list loaded from global.R
  autres_ouvrages <- shiny_deval_list[[input$selectize_espece]][["Loire-Bretagne"]][["datadam"]] %>%
    filter(op_id %in% op_list)
  Encoding(ouvrages_fils$hpp_name) <- "UTF-8"
  Encoding(autres_ouvrages$op_placename) <- "UTF-8"
  Encoding(thishpp$hpp_name) <- "UTF-8"
  Encoding(thishpp$op_placename) <- "UTF-8"
  Encoding(thishpp$author_last_update) <- "UTF-8"
  # this has been saved on Cedric Computer so always will be latin1
  ouvrages_fils$hpp_name <- stringi::stri_trans_general(ouvrages_fils$hpp_name, "latin-ascii")
  autres_ouvrages$op_placename <- stringi::stri_trans_general(autres_ouvrages$op_placename, "latin-ascii")

  fluidPage(
    div("Dam level information", style = "color:", style = paste("color:", I(PRIMARY), ";font-size: 32px;"), align = "center"),
    br(),
    HTML(paste(
      "<div style = 'background-color: ", switch(input$dark_mode,
        "light" = "#e5e5e5",
        "dark" = "#1a1a1a"
      ), "; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
      "<p align='left'><li> Dam:<strong>", stringi::stri_trans_general(thishpp$op_placename, "latin-ascii"), "</strong></li><br>",
      "<li>", "Code:<strong>", thishpp$id_original, "</strong></li><br>",
      "<li>", "HPP:<strong>", stringi::stri_trans_general(thishpp$hpp_name, "latin-ascii"), "</strong></li><br>",
      "<li>", "Code:<strong>", thishpp$hpp_id_original, "</strong></li><br>",
      "<li>", "Joined dams (hpp):<strong>", paste(apply(ouvrages_fils[, c("hpp_name", "hpp_id_original")], 1, paste, collapse = "-"), collapse = ""), "</strong></li><br>",
      "<li>", "Other joined dams:<strong>", paste(apply(autres_ouvrages[, c("op_placename", "id_original")], 1, paste, collapse = "-"), collapse = ""), "</strong></li><br>",
      "<li>", "Dam height:<strong>", thishpp$po_obstruction_height, "m</strong></li><br>",
      "<li>", "Comment on height:<strong>", paste(stringi::stri_trans_general(thishpp$author_last_update, "latin-ascii"), " : ", thishpp$comment_update), "</strong></li><br>",
      "</div>"
    ))
  )
}) # %>%   bindCache(list_deval_layer(), input$dark_mode)