
output$value_boxes <- renderUI({
  val_deval <- val_deval() # a list
  basin_label <- deval_basin()$label
  # a basin can have no production of the species (T_dagger NaN) or no
  # hydropower dam (mean_tau NaN) (#96)
  fmt_or_dash <- function(fmt, x, otherwise = "–") if (is.finite(x)) sprintf(fmt, x) else otherwise
  # numbers with a non-breaking space as thousands separator, never cut on two lines
  fmt_n <- function(x) format(round(x), big.mark = " ", scientific = FALSE)
  # species names, plural, with the agreement of the participles
  sp <- switch(input$selectize_espece,
               "eel" = list(name = "anguilles argentées", killed = "tuées", produced = "produites",
                            none = "Aucune anguille argentée", none_produced = "n'est produite"),
               "sat" = list(name = "smolts", killed = "tués", produced = "produits",
                            none = "Aucun smolt", none_produced = "n'est produit"))
  box_mortalite_bassin <- value_box(
    title = sprintf("MORTALITE BASSIN : %s", basin_label),
    value = fmt_or_dash("%s%%", val_deval$T_dagger),
    tags$p(paste0("Taux de mortalité (", sp$name, ")")),
    # formula in plain HTML/CSS and not with MathJax (#96): MathJax is loaded
    # asynchronously, the raw formula was shown before being typeset
    tags$span(
      style = "font-family: 'Times New Roman', serif; font-style: italic; font-size: 1.15em; display: inline-flex; align-items: center; gap: 0.3em;",
      "T†", "=",
      tags$span(
        style = "display: inline-flex; flex-direction: column; align-items: center; font-size: 0.85em; line-height: 1.15;",
        tags$span("N†", style = "border-bottom: 1px solid currentColor; padding: 0 0.15em;"),
        tags$span("N")
      )
    ),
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
    tooltip(bsicons::bs_icon("info-circle", title = "Nombre de poissons morts"),
            # N dagger and N of the formula T dagger = N dagger / N (#96)
            sprintf("N† = %s %s %s dans les turbines, sur N = %s %s %s dans le bassin, au cours de leur dévalaison jusqu'à l'estuaire.",
                    fmt_n(val_deval$"Ndagger(sumnbmort)"), sp$name, sp$killed,
                    fmt_n(val_deval$N), sp$name, sp$produced),
            if (!is.null(deval_basin()$idsegment)) {
              tagList(tags$br(), "Les ouvrages situés en aval, hors du bassin, sont compris.")
            })
  
  
  # the three boxes are restricted to the basin selected in the sidebar (#96)
  basin_selected <- !is.null(deval_basin()$idsegment)
  box_mortalite_ouvrage <- value_box(
    title = sprintf("MORTALITE MOYENNE : %s", basin_label),
    # rates in % like the mortality of the basin (#96)
    value = fmt_or_dash("%.1f%%", 100 * val_deval$mean_tau),
    # value=withMathJax(sprintf("$$\\tau~%.0f$$", val_deval$mean_tau)),
    tags$p(if (is.finite(val_deval$mean_tau)) "Au droit des ouvrages" else "Aucun ouvrage hydroélectrique dans le bassin"),
    showcase = bsicons::bs_icon("hypnotize"),
    fill = TRUE # ,
    # theme = "bg-gradient-teal-blue"
  ) %>%
    tooltip(
      bsicons::bs_icon("info-circle", title = "Mortalité moyenne"),
      # underlined headings and indented lines, left aligned (bslib centers the
      # text of the tooltips) (#96)
      tags$div(
        style = "text-align: left;",
        tags$u("Au droit des ouvrages"),
        tags$div(style = "padding-left: 1em;",
                 fmt_or_dash(paste0("Moyenne des mortalités des ", fmt_n(val_deval$n_dam),
                                    " ouvrages hydroélectriques du bassin sur lesquels les données étaient suffisantes pour calculer un taux de mortalité = %.1f%%."),
                             100 * val_deval$mean_tau,
                             otherwise = "Aucun ouvrage hydroélectrique dans le bassin.")),
        tags$u("Sur les parcours jusqu'à la mer", style = "display: inline-block; margin-top: 0.5em;"),
        tags$div(style = "padding-left: 1em;",
                 fmt_or_dash(paste0("Mortalité cumulée moyenne des tronçons du bassin",
                                    if (basin_selected) ", ouvrages en aval hors du bassin compris" else "",
                                    " (les tronçons sans ouvrage en aval ont une mortalité nulle) = %.1f%%."),
                             100 * val_deval$mean_tau_zetta)),
        tags$div(style = "padding-left: 1em;",
                 fmt_or_dash("Même moyenne limitée aux tronçons situés en amont d'au moins un ouvrage = %.1f%%.",
                             100 * val_deval$mean_tau_zetta_up,
                             otherwise = "Aucun tronçon du bassin n'est situé en amont d'un ouvrage."))
      ),
      # wider than the default 200px (www/custom.css)
      options = list(customClass = "wide-tooltip")
    )
  box_production <- value_box(
    title = sprintf("PRODUCTION DU BASSIN : %s", basin_label),
    value = fmt_n(val_deval$N),
    tags$p(switch(input$selectize_espece,"eel" = "Anguilles argentées ","sat" = "Smolts ")),
    showcase = bsicons::bs_icon("water"),
    fill = TRUE #,
    #theme = "bg-gradient-teal-orange"
  ) %>%
    tooltip(bsicons::bs_icon("info-circle", title = "Production aval"),
            if (isTRUE(val_deval$N > 0) && isTRUE(val_deval$Ndown_n == 0)) {
              # no fish at all downstream from the dams (tested on the number,
              # not on the rounded percentage)
              sprintf("%s du bassin %s %s en aval des ouvrages hydroélectriques.",
                      sp$none, basin_label, sp$none_produced)
            } else {
              fmt_or_dash(sprintf("%%.0f%%%% des %s du bassin %s sont %s en aval des ouvrages hydroélectriques. Ces individus ne subissent aucune mortalité à la dévalaison dans les turbines.",
                                  sp$name, basin_label, sp$produced),
                          val_deval$Ndown,
                          otherwise = sprintf("Aucune production de %s dans le bassin %s.", sp$name, basin_label))
            })
  layout_columns(class = "mb-0", box_mortalite_bassin, box_mortalite_ouvrage, box_production) #
}) 
# here list_deval will always be the same, there is no side effect of using val_deval() so this avoid unnecessary computation
#bindCache(list_deval(), input$dark_mode)
output$plotlyeelmig <- renderPlotly({
  # Without req, when the app first starts, input$species might still be NULL (or empty), 
  # and code that depends on it can fail. 
  req(input$selectize_migration)
  g <- ggplot(mf, aes(Q, Percentage, fill = loc)) +
    geom_line(aes(color = loc)) +
    geom_point(aes(color = loc)) +
    geom_col(alpha = 0.5, data = subset(mf, loc == input$selectize_migration), show.legend = FALSE) +
    scale_colour_manual(values = c(I(PRIMARY), I(SECONDARY), I(DANGER), I(WARNING), I(SUCCESS))) +
    scale_fill_manual(values = c(I(PRIMARY), I(SECONDARY), I(DANGER), I(WARNING), I(SUCCESS)))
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
  # removed even if list_deval_layer() stops on a validate()
  on.exit(shinybusy::remove_modal_spinner(), add = TRUE)
  m <- d_mapview(
    ldeval_layer = list_deval_layer(),
    dark_mode = input$dark_mode,
    ouvrages_potentiels = input$selectize_ouvrages_potentiels
  )
  m@map
}) # %>%
# bindCache(list_deval_layer(), input$dark_mode)

# reactive part on leaflet

## reactive values for dam rvdam
rvdam <- reactiveValues()
rvdam$op_id_pere <- vector()

# the selected dam may not be in the new basin (#96), ignoreNULL = FALSE as
# going back to "Tous" sets the input to NULL
observeEvent(input$selectize_bassin, {
  rvdam$op_id_pere <- vector()
}, ignoreInit = TRUE, ignoreNULL = FALSE)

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
    # removed even if list_deval_layer() stops on a validate()
    on.exit(shinybusy::remove_modal_spinner(), add = TRUE)
    # selected_dam is intentionally NOT read here (and so is not a reactive
    # dependency of this render): highlighting/scrolling to the selected dam
    # is handled via DT::dataTableProxy (selectRows/selectPage) below instead,
    # so that selecting a dam does not force a full table rebuild (which used
    # to reset the page and fight with selectPage()).
    ldeval_layer <- list_deval_layer()
    validate(need(sum(!is.na(ldeval_layer$mortouvrage_layer$mort_rate)) > 0,
                  message = sprintf("Aucun ouvrage hydroélectrique avec une mortalité calculée dans le bassin %s",
                                    deval_basin()$label)))
    dt <- fun_tableau_mortalite_ouvrage(
      ldeval_layer = ldeval_layer,
      selected_dam = NULL,
      espece = input$selectize_espece,
      basin = input$selectize_basin,
      repartition = input$selectize_repartition,
      migration = input$selectize_migration,
      model_missing = input$selectize_ouvrages_potentiels
    )
    return(dt)
  }, server = FALSE)
  
) #%>% bindCache(list_deval_layer(), input$dark_mode)

output$plotlyflow <- renderPlotly({
  validate(need(length(rvdam$op_id_pere) > 0, "cliquez sur un ouvrage"))
  funplotly_flow(
    input = input,
    ldeval = list_deval(),
    ldeval_origin = shiny_deval_list,
    op_id. = rvdam$op_id_pere,
    dark_mode = input$dark_mode
  )
}) # %>%    bindCache(list_deval(), input$dark_mode, rvdam)

output$plotlyquantileflowmortality <- renderPlotly({
  validate(need(length(rvdam$op_id_pere) > 0, "cliquez sur un ouvrage"))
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
  validate(need(length(rvdam$op_id_pere) > 0, "cliquez sur un ouvrage"))
  validate(need(input$selectize_espece == "eel", message = "Taille constante pour le saumon, 0.15 en Bretagne, 0.18 sur la Loire"))
  
  funplotly_size(input,
                 ldeval_origin = shiny_deval_list,
                 op_id. = rvdam$op_id_pere,
                 dark_mode = input$dark_mode,
                 species = input$selectize_espece
  )
  # check because this function returns a ggplot
}) # %>%  bindCache(input$dark_mode, rvdam)

output$plotlysexeel <- renderPlotly({
  validate(need(length(rvdam$op_id_pere) > 0, "cliquez sur un ouvrage"))
  validate(need(input$selectize_espece == "eel", message = "Pas de valeur pour les smolts"))
  funplotly_sexeel(input,
                   ldeval_origin = shiny_deval_list,
                   op_id. = rvdam$op_id_pere,
                   dark_mode = input$dark_mode
  )
  # check because this function returns a ggplot
}) # %>%   bindCache(input$dark_mode, rvdam)


output$calculationcodetable <- renderDataTable({
  validate(need(length(rvdam$op_id_pere) > 0, "cliquez sur un ouvrage"))
  dark_mode <- input$dark_mode # to trigger change in color
  turbineassumptiontable(
    ldeval = list_deval(),
    selected_dam = rvdam$op_id_pere,
    species = input$selectize_espece)
})

output$turbinetable <- renderDataTable({
  validate(need(length(rvdam$op_id_pere) > 0, "cliquez sur un ouvrage"))
  dark_mode <- input$dark_mode # to trigger cha
  turbinetable(ldeval = list_deval(), 
               selected_dam = rvdam$op_id_pere, 
               species = input$selectize_espece)
}) #### %>%bindCache(list_deval())  # Cannot call `bindCache()` on this object because it is marked as not cacheable.

output$stationhydroreference <- renderUI({
  validate(need(length(rvdam$op_id_pere) > 0, "cliquez sur un ouvrage"))
  tt <- d_getdamorigin(input, ldeval_origin = shiny_deval_list, op_id. = rvdam$op_id_pere)
  fluidPage(
    div("Débits extrapolés", style = paste("color:", switch(input$dark_mode,
                                                            "light" = I(PRIMARY),
                                                            "dark" = "white"
    ), ";font-size: 24px;"), align = "center"),
    br(),
    HTML(
      paste(
        "<div style = 'background-color: ", switch(input$dark_mode,
                                                   "light" = "#e5e5e5",
                                                   "dark" = "#1a1a1a"
        ), "; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
        paste(
          "<p align='left'><li>", "Hydro station réference : <strong>", tt$code_hydro_station, "</strong></li><br>",
          "<li>", "sur segment<strong>", tt$station_idsegment, "</strong></li><br>",
          "<li>", "La valeur a été extrapolée au segment<strong>", tt$idsegment, "</strong></li><br>",
          "<li>", "A partir du segment", tt$idsegment_source_flow, "comme valeur de débit source :<strong>", tt$idsegment_q50, "</strong></li><br>",
          # "Corresponding to a basin surface of ", tt$idsegment_surfacebvm2/10^6, " millions m2 "<br>",
          "<li>", "Le Q50 à la station (Octobre - Avril) est <strong>", tt$station_q50, "m<sup>3</sup>/s</strong></li><br>",
          "<li>", "Le Q50 extrapolé au niveau du segment est <strong>", round(tt$segment_q_1004_50, 2), "m<sup>3</sup>/s</strong></li></p>",
          "</div>"
        )
      )
    )
  )
}) # %>%
# bindCache(list_deval(), rvdam)


output$htmltrashrack <- renderUI({
  validate(need(length(rvdam$op_id_pere) > 0, "cliquez sur un ouvrage"))
  op_id_pere <- rvdam$op_id_pere
  thishpp <- d_getdamorigin(input, ldeval_origin = shiny_deval_list, op_id. = rvdam$op_id_pere)
  downstream_mitigation_measure <- thishpp$mitigation_measure_no_id
  downstream_mitigation_measure <- dplyr::recode(downstream_mitigation_measure,
                                                 `282` = "water intake",
                                                 `283` = "Fish friendly turbine",
                                                 `284` = "Fish adapted Management"
  )
  
  fluidPage(
    div("Informations sur la Dévalaison", 
        style = paste("color:", 
                      switch(input$dark_mode,
                             "light" = I(PRIMARY),
                             "dark" = "white"
                      ),";font-size: 24px;"),
        align = "center"),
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
          "<li>", "Présence bypass:<strong>", thishpp$hpp_presence_bypass, "</strong></li><br>",
          "<li>", "Présence grille:<strong>", thishpp$hpp_presence_of_bar_rack, "</strong></li><br>",
          "<li>", "Ecartement barreaux:<strong>", thishpp$hpp_bar_rack_space, "</strong></li><br>",
          "<li>", "Surface plan de grille:<strong>", thishpp$hpp_surface_bar_rack, "</strong></li><br>",
          "<li>", "Inclinaison plan de grille:<strong>", thishpp$hpp_inclination_bar_rack, "</strong></li><br>",
          "<li>", "Presence bypass sur plan grille:<strong>", thishpp$hpp_presence_bypass_trashrack, "</strong></li><br>",
          "<li>", "Nombre bypass sur plan de grille:<strong>", thishpp$hpp_nb_trashrack_bypass, "</strong></li><br>",
          "<li>", "Débit total bypass:<strong>", thishpp$hpp_total_flow_bypass, "</strong></li><br>"
        )
      )
    ), br(),
    fluidRow(
      div("Dévalaison", style = "color:", 
          style = paste("color:", switch(input$dark_mode,
                                         "light" = I(PRIMARY),
                                         "dark" = "white"
          ), ";font-size: 24px;"), align = "center"),
      br(),
      HTML(
        "<div style = 'background-color: ", switch(input$dark_mode,
                                                   "light" = "#e5e5e5",
                                                   "dark" = "#1a1a1a"
        ), "; width: 100%; padding: 8px 12px; border-radius: 3px;'>",
        paste(
          "<li>", "Profondeur à l'aval:", "<strong>", thishpp$po_downs_water_depth, "</strong></li><br>",
          "<li>", "Hauteur de chute:", "<strong>", thishpp$po_obstruction_height, "m</strong></li><br>",
          "<li>", "Mesures de gestion pour la dévalaison:", "<strong>", downstream_mitigation_measure, "</strong></li><br>",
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
    div("Information sur l'ouvrage", 
        style = paste("color:", 
                      switch(input$dark_mode,
                             "light" = I(PRIMARY),
                             "dark" = "white"
                      ),";font-size: 24px;"),
        align = "center"),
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
      "<li>", "Barrages joints (hpp):<strong>", paste(apply(ouvrages_fils[, c("hpp_name", "hpp_id_original")], 1, paste, collapse = "-"), collapse = ""), "</strong></li><br>",
      "<li>", "Autres barrages joints:<strong>", paste(apply(autres_ouvrages[, c("op_placename", "id_original")], 1, paste, collapse = "-"), collapse = ""), "</strong></li><br>",
      "<li>", "Hauteur d'ouvrage:<strong>", thishpp$po_obstruction_height, "m</strong></li><br>",
      "<li>", "Commentaires sur la hauteur:<strong>", paste(stringi::stri_trans_general(thishpp$author_last_update, "latin-ascii"), " : ", thishpp$comment_update), "</strong></li><br>",
      "</div>"
    ))
  )
}) # %>%   bindCache(list_deval_layer(), input$dark_mode)

