# this is the server part of tablepanelmont2 (scenarios)


# this should be the folder loaded in global.R currently shiny/shinydata/userdata
# from this folder shiny/shinydata/userdata/Vilaine
# should be created
if (!dir.exists(folder_save_root)) stop(sprintf("dir %s% n'est pas crée"))

# print the folder name below the input

input_basin_name <- reactiveVal()

# when input_selectize_bassin is clicked, the name of the basin used for the folder is updated
observeEvent(
  eventExpr = input$selectize_bassin,
  handlerExpr = {
    # grands ensembles of devalpomi are not montepomi sub basins, no folder (#96)
    if (any(input$selectize_bassin %in% DEVAL_ONLY_BASINS)) return()
    input_basin_name(names(ui_mont_listbasins[input$selectize_bassin == ui_mont_listbasins]))
    if (!file.exists(file.path(folder_save_root, input_basin_name()))) {
      dir.create(file.path(folder_save_root, input_basin_name()), showWarnings = FALSE)
    } 
  },
  ignoreInit = TRUE
)



# reactive, loads the file in folder_save_root
files_mont2 <- reactive({
  input$save_btn_mont2
  return(list.files(file.path(folder_save_root, input_basin_name()),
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
  validate(need(!any(input$selectize_bassin %in% DEVAL_ONLY_BASINS), message = MSG_DEVAL_ONLY_BASIN)) # #96
  req(!is.null(layer_data()$dam_layer))
  req(finished_subasin_load())
  m1 <- m_mapview_dam(layer_data()$dam_layer,
                      dark_mode = input$dark_mode,
                      dam_mode = "cluster"
  )
  m2 <- m_mapview_river(
    predictions = predreact()$pred$predactu,
    rivermap = rn,
    output = "none",
    dark_mode = input$dark_mode
  )
  m3 <- m2 + m1
  m3@map
})

# --- link between tableau_ouvrage_select and carte_ouvrage_select ----------
# same principle as rvdam_actu in server_mont1.R, keyed on "id" (the numeric
# key shared by dam_layer, dam_data and selected_dam(), all derived from the
# same m_create_dam_layer() output). Unlike a first attempt at this, the table
# highlight below uses DT's own row-selection extension (as in
# fun_tableau_ouvrage_rank.R / server_mont1.R) instead of custom JS: a
# selectable "column" mode was declared on this table but nothing in the app
# actually reads a column selection from it, so switching it to row selection
# doesn't remove any working feature, and gets us DT's native (and reliable)
# row highlighting + DT::dataTableProxy()/selectRows() for free.
rvdam_scenario <- reactiveValues(id = vector(), nonce = 0)

# sets the focused dam and always invalidates the highlight/scroll observers
# below, even when the id doesn't change from its current value: a
# reactiveValues field does NOT invalidate its readers on a same-value
# reassignment (e.g. searching for a dam then clicking that very dam's marker
# to add it would otherwise leave the table unhighlighted, since the id is
# unchanged even though the table itself just gained a new row)
focus_dam <- function(id) {
  rvdam_scenario$id <- id
  rvdam_scenario$nonce <- isolate(rvdam_scenario$nonce) + 1
}

# --- search field on carte_ouvrage_select (#89) -----------------------------
# populate the search box's choices (Code ROE) whenever the basin's dam layer
# changes; server = TRUE keeps this fast even for a basin with many dams
observeEvent(layer_data(), {
  dam_layer <- layer_data()$dam_layer
  req(!is.null(dam_layer))
  choices <- setNames(dam_layer$id_original, sprintf("%s - %s", dam_layer$id_original, dam_layer$op_placename))
  updateSelectizeInput(
    session, "search_ouvrage_carte_select",
    choices = choices, selected = character(0), server = TRUE
  )
})

# picking an ouvrage in the search field focuses it, reusing the same
# highlight/pan-zoom (and table row selection) as a map or table click
observeEvent(input$search_ouvrage_carte_select, {
  req(input$search_ouvrage_carte_select)
  dam_layer <- layer_data()$dam_layer
  match_row <- dam_layer[dam_layer$id_original == input$search_ouvrage_carte_select, ]
  if (nrow(match_row) > 0) {
    focus_dam(match_row$id[1])
  }
}, ignoreInit = TRUE)

# Handle carte_ouvrage_select click event: clicking a marker adds it to the
# scenario table (existing behaviour) and, in any case, focuses/highlights it
observeEvent(input$carte_ouvrage_select_marker_click, {
  click <- input$carte_ouvrage_select_marker_click
  # clicking the magenta highlight circle (added with layerId "focus_<id>",
  # see the rvdam_scenario$id observer below) reports that prefixed id rather
  # than the real marker's plain numeric one; normalize back to compare
  clicked_id <- click$id
  if (is.character(clicked_id) && startsWith(clicked_id, "focus_")) {
    clicked_id <- as.numeric(sub("^focus_", "", clicked_id))
  }
  selected_point <- subset(
    layer_data()$dam_data[, c("id", "id_original", "op_placename", "po_obstruction_height", "po_presence_pass", "ouvrage_aval", "supprime_ligne")],
    id == clicked_id
  )
  if (nrow(selected_point) > 0) {
    if (!selected_point$id %in% selected_dam()$id) {
      selected_dam(rbind(selected_dam(), selected_point))
    } else {
      showNotification("Point déjà sélectionné!", type = "error")
    }
    focus_dam(selected_point$id)
  }
})

# selecting a row in tableau_ouvrage_select (native DT row selection) focuses
# the corresponding dam. Row indices refer to selected_dam()'s row order,
# unchanged by datatable() here (no arrange()/sort applied before display, the
# sort #81 is applied to selected_dam() itself).
observeEvent(input$tableau_ouvrage_select_rows_selected, {
  row_selected <- selected_dam()[input$tableau_ouvrage_select_rows_selected, ]
  focus_dam(row_selected$id)
}, ignoreInit = TRUE)

# highlight + scroll to the focused dam's row, from either a map click or a
# row click, via DT's own selection proxy (mirrors server_mont1.R). Keyed on
# nonce (see focus_dam()), not id directly, so this reliably re-runs even
# when the same dam is focused twice in a row.
observeEvent(rvdam_scenario$nonce, {
  table_proxy <- DT::dataTableProxy("tableau_ouvrage_select")
  if (length(rvdam_scenario$id) == 0) {
    DT::selectRows(table_proxy, NULL)
  } else {
    row_index <- which(selected_dam()$id %in% rvdam_scenario$id)
    if (length(row_index) > 0) {
      DT::selectRows(table_proxy, row_index)
      # the card's body scrolls (fixed max_height); center the selected row
      # within it. A short delay lets DT finish applying the selection.
      shinyjs::runjs(
        "setTimeout(function() {
           var el = document.querySelector('#tableau_ouvrage_select table.dataTable tbody tr.active');
           if (el) el.scrollIntoView({block: 'center', behavior: 'smooth'});
         }, 150);"
      )
    }
  }
}, ignoreInit = TRUE)

# Style used to highlight the focused dam on the map
SELECTED_DAM_SCENARIO_COLOR <- "#FF00FF" # magenta
SELECTED_DAM_SCENARIO_RADIUS <- 18
SELECTED_DAM_SCENARIO_WEIGHT <- 5
SELECTED_DAM_SCENARIO_FILL_OPACITY <- 0.35

# highlight + pan/zoom the map to the focused dam, from either the table or a
# map click, without re-rendering the whole map (leafletProxy avoids losing
# zoom/pan and is fast since it does not touch the underlying data). Keyed on
# nonce for the same reason as the table highlight observer above.
observeEvent(rvdam_scenario$nonce, {
  proxy <- leafletProxy("carte_ouvrage_select")
  proxy %>% clearGroup("focused_dam_scenario")
  if (length(rvdam_scenario$id) > 0) {
    dam_layer <- layer_data()$dam_layer
    selected_rows <- dam_layer[dam_layer$id %in% rvdam_scenario$id, ]
    if (nrow(selected_rows) > 0) {
      proxy %>% addCircleMarkers(
        data = selected_rows,
        radius = SELECTED_DAM_SCENARIO_RADIUS,
        color = SELECTED_DAM_SCENARIO_COLOR,
        weight = SELECTED_DAM_SCENARIO_WEIGHT,
        fillColor = SELECTED_DAM_SCENARIO_COLOR,
        fillOpacity = SELECTED_DAM_SCENARIO_FILL_OPACITY,
        opacity = 1,
        # without a layerId, clicking the highlight circle itself (drawn on
        # top of the real dam marker) reports no id, and carte_ouvrage_select's
        # marker_click handler silently does nothing — the click has to land
        # on the small marker peeking out from underneath to work. Prefixed
        # rather than reusing the plain id: layerId must be unique across the
        # whole map, and the real marker underneath already uses that id
        # (reusing it would make leaflet replace/detach that marker from its
        # cluster instead of adding a separate highlight layer).
        layerId = paste0("focus_", selected_rows$id),
        group = "focused_dam_scenario"
      )
      coords <- sf::st_coordinates(selected_rows)[1, ]
      # zoomed in further than mont1's equivalent (11): this map uses
      # clustering (dam_mode = "cluster"), and leaflet.markercluster groups
      # markers by on-screen pixel distance, which shrinks in real-world
      # terms as zoom increases — at 11, a focused dam can still land inside
      # a cluster badge instead of showing individually. This only affects
      # the auto-recenter after a search/click/table selection, not the
      # general clustering behavior or the user's own manual zoom/pan.
      proxy %>% setView(lng = unname(coords["X"]), lat = unname(coords["Y"]), zoom = 17)
    }
  }
}, ignoreInit = TRUE)

# create a reactive variable which is a table with the structure of dam_data
selected_dam_rv <- reactiveVal(
  value = data.frame(
    "id" = NA,
    "id_original" = NA,
    "op_placename" = NA,
    "po_obstruction_height" = NA,
    "po_presence_pass" = NA,
    "ouvrage_aval" = NA,
    "supprime_ligne" = NA
  )[0, ]
)
# #81 the table is always sorted by river and distance to the sea (see
# m_build_dam_river_order), whatever the way dams are added (map, downstream dams,
# loaded file...). Used as a reactiveVal: selected_dam() to read, selected_dam(x) to set
selected_dam <- function(value) {
  if (missing(value)) return(selected_dam_rv())
  selected_dam_rv(m_sort_dam_table(value, dam_river_order))
}

# table displayed : river and distance to the sea are added after op_placename,
# they are not in selected_dam() (not editable, saved in the csv for information and
# removed when loaded, see m_read_scenario_csv)
display_selected_dam <- function(sel) {
  i <- match(sel$id_original, dam_river_order$id_original)
  pos <- match("op_placename", colnames(sel))
  cbind(
    sel[, seq_len(pos), drop = FALSE],
    cours_eau = dam_river_order$cours_eau[i],
    distance_mer_km = dam_river_order$distance_mer_km[i],
    sel[, -seq_len(pos), drop = FALSE]
  )
}



# Display selected data
output$tableau_ouvrage_select <- renderDT(
  {
    sel <- selected_dam()
    # when edited the datatable with
    if (is.logical(sel$po_presence_pass)) {
      sel$po_presence_pass <- logical_to_checkbox(
        vec = sel$po_presence_pass,
        name = "po_presence_pass",
        id = sel$id,
        replace_na_with_false = TRUE
      )
      sel$ouvrage_aval <- logical_to_checkbox(
        vec = sel$ouvrage_aval,
        name = "ouvrage_aval",
        id = sel$id,
        replace_na_with_false = FALSE
      )
      sel$supprime_ligne <- logical_to_checkbox(
        vec = sel$supprime_ligne,
        name = "supprime_ligne",
        id = sel$id,
        replace_na_with_false = FALSE
      )
    }
    sel <- display_selected_dam(sel)
    datatable(
      data = sel,
      escape = FALSE,
      # column index 0 is the rownames
      editable = list(target = "cell", disable = list(columns = match(c("cours_eau", "distance_mer_km"), colnames(sel)))),
      style = "bootstrap",
      selection = "single",
      options = list(
        paging = FALSE,
        dom = "t"
      ),
      callback = JS("
                // Listen for column ouvrage_aval changes
                table.on('change', 'input.chk-ouvrage_aval', function() {
                  var id = $(this).data('id');
                  var checked = $(this).is(':checked');
                  Shiny.setInputValue('update_ouvrage_aval', {id: id, value: checked}, {priority: 'event'});
                });

                // Listen for column po_presence_pass changes
                table.on('change', 'input.chk-po_presence_pass', function() {
                  var id = $(this).data('id');
                  var checked = $(this).is(':checked');
                  Shiny.setInputValue('update_po_presence_pass', {id: id, value: checked}, {priority: 'event'});
                });

                // Listen for column supprime_ligne changes
                table.on('change', 'input.chk-supprime_ligne', function() {
                  var id = $(this).data('id');
                  var checked = $(this).is(':checked');
                  Shiny.setInputValue('update_supprime_ligne', {id: id, value: checked}, {priority: 'event'});
                });
              ")
    )
  },
  server = TRUE
)


# Update ouvrage_aval column
observeEvent(input$update_ouvrage_aval, {
  sel <- selected_dam()
  sel$ouvrage_aval[sel$id == input$update_ouvrage_aval$id] <- input$update_ouvrage_aval$value
  selected_dam(sel)
})

# Update po_presence_pass column
observeEvent(input$update_po_presence_pass, {
  sel <- selected_dam()
  sel$po_presence_pass[sel$id == input$update_po_presence_pass$id] <- input$update_po_presence_pass$value
  selected_dam(sel)
})

# Update supprime_ligne column
observeEvent(input$update_supprime_ligne, {
  sel <- selected_dam()
  sel$supprime_ligne[sel$id == input$update_supprime_ligne$id] <- input$update_supprime_ligne$value
  selected_dam(sel)
})


observeEvent(input$tableau_ouvrage_remove_line, {
  sel <- selected_dam()
  selected_rows <- which(sel$supprime_ligne)
  if (length(selected_rows) > 0) {
    sel <- sel[-selected_rows, ]
    selected_dam(sel)
  }
})



# Observe the tableau_ouvrage_select_edit and modify the select_dam reactive table
# EditData Edit a data object using the information from the editor in a DataTable
# info is obtained from input$tableId_cell_edit from Shiny, and is a data frame
# containing columns row, col, and value
observeEvent(input$tableau_ouvrage_select_cell_edit, {
  sel <- selected_dam()
  # the displayed table has more columns than selected_dam() (display_selected_dam),
  # the edited column is found by its name. No proxy, the table is rendered again
  # when selected_dam() changes.
  info <- input$tableau_ouvrage_select_cell_edit
  info$col <- match(colnames(display_selected_dam(sel))[info$col], colnames(sel))
  # might be character if already displayed as '<input type="checkbox" class ="chk-'...
  selected_dam(
    editData(
      data = sel,
      info = info
    )
  )
})


# Save selected dam to a file
observeEvent(input$save_btn_mont2, {
  basin_name <- input_basin_name()
  # without sub basin ("tous") input_basin_name() is NULL or character(0),
  # the folder is found from the dams (#82)
  if (length(basin_name) == 0 || basin_name == "") {
    sel <- selected_dam()
    if (!is.null(sel) && nrow(sel) > 0 && !is.null(ui_mont_basin_segments)) {
      found <- m_find_subbasin(
        id_original = sel$id_original,
        dam_rios = dam_rios,
        dam_rios_shp = dam_rios_shp,
        basin_segments = ui_mont_basin_segments
      )
      if (!is.null(found$sous_bassin)) {
        basin_name <- names(ui_mont_listbasins)[match(found$sous_bassin, ui_mont_listbasins)]
        dir.create(file.path(folder_save_root, basin_name), showWarnings = FALSE)
      }
    }
  }
  if (input$input_table_name == "" || length(basin_name) == 0 || basin_name == "") {
    showNotification("Il faut sélectionner le dossier et le fichier",
                     type = "error"
    )
  } else {
    file_path <- paste0(file.path(folder_save_root, basin_name, input$input_table_name), ".csv")
    # CP1252 and write.csv2 (sep ";", dec ",") for Excel in French #86, see m_read_scenario_csv
    write.csv2(display_selected_dam(selected_dam()),
              file = file_path,
              row.names = FALSE,
              fileEncoding = "CP1252"
    )
    showNotification(sprintf("Enregistrement réussi dans %s/%s.csv", basin_name, input$input_table_name), type = "message")
  }
})

# Génère un tableau avec l'ensemble des ouvrages du bassin
# pour créer le scenario de référence
observeEvent(input$generate_btn_mont2, {
  if (input_basin_name() == "") {
    showNotification("Attention vous n'avez pas selectionné de sous-bassin",
                     type = "warning"
    )
  } else {
      
      new_dams <- layer_data()$dam_data
      selected_dam(new_dams)
      showNotification("Chargement de l'ensemble des ouvrages du bassin", type = "message")
      updateTextInput(
        inputId = "input_table_name",
        label = "Nom du tableau (chargé)",
        value = tools::file_path_sans_ext(input$input_load_file_mont2),
        placeholder = NULL
      )
  }
})



# List saved files in the selected folder
observe({
  if (length(files_mont2()) > 0) {
    updateSelectizeInput(session, "input_load_file_mont2",
                      label = "Chargement du fichier:",
                      choices = files_mont2(),
                      selected = tail(files_mont2(), 1)
    )
    updateSelectizeInput(session, "selectize_choix_scenario_mont3",
                      label = "Choix des scenarios",
                      choices = gsub(".csv", "", files_mont2()),
                      selected = gsub(".csv", "", files_mont2()),
                      server = TRUE
    )
    updateSelectizeInput(session, "selectize_choix_scenario_reference_mont3",
                      label = "Choix du scénario de référence",
                      choices = c(gsub(".csv", "", files_mont2()), "current"),
                      selected = "current",
                      server = TRUE
    )
  }
}) # end observe


# Load selected file
observeEvent(
  input$load_btn_mont2,
  {
    if (input_basin_name() == "") {
      showNotification("Attention vous n'avez pas selectionné de sous-bassin",
                       type = "warning"
      )
    } else {
      file_path <- file.path(folder_save_root, input_basin_name(), input$input_load_file_mont2)
      if (file.exists(file_path)) {
        new_dams <- m_read_scenario_csv(file_path)
        selected_dam(new_dams)
        showNotification("Chargement réussi!", type = "message")
        updateTextInput(
          inputId = "input_table_name",
          label = "Nom du tableau (chargé)",
          value = tools::file_path_sans_ext(input$input_load_file_mont2),
          placeholder = NULL
        )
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
      layer_data()$dam_data[0, ]
    ))
    showNotification("Tableau nettoyé!", type = "message")
  }
)

# Observe le tableau pour la présence d'ouvrages en aval et rajoute des lignes
# le cas échéant.
observeEvent(
  eventExpr = {
    input$button_load_ouvrage_aval
  },
  handlerExpr = {
    # identifie la ligne selectionnée et renvoie l'ouvrage
    ouv_id <- selected_dam()[selected_dam()$ouvrage_aval, "id_original"]
    if (length(ouv_id) == 0) {
      showNotification("Il faut sélectionner avoir au moins un ouvrage coché pour la colonne ouvrage aval",
                       type = "warning"
      )
    } else {
      id_original_aval <- select_downstream_dam(pred = predreact(), ouv_id = ouv_id)
      selected_dam_new <- layer_data()$dam_data[, c("id", "id_original", "op_placename", "po_obstruction_height", "po_presence_pass", "ouvrage_aval", "supprime_ligne")] |>
        filter(id_original %in% id_original_aval)
      sel <- selected_dam()
      selected_dam_new <- anti_join(selected_dam_new, sel, by = "id_original")
      sel <- rbind(selected_dam_new, sel)
      sel$ouvrage_aval <- FALSE
      selected_dam(sel)
    }
  }
)


observeEvent(input$button_mont2_zero, {
  sel <- selected_dam()
  sel$po_obstruction_height <- 0
  selected_dam(sel)
})

# #82 when the calculation is launched without sub basin ("tous"), the sub basin
# is found from the selected dams, selected in selectize_bassin (which reloads
# predreact() in server_mont0.R) and the calculation is relaunched once loaded.
pending_basin <- reactiveVal(NULL)
relaunch_calcul <- reactiveVal(0)

observe({
  req(pending_basin())
  req(params()$sous_bassin == pending_basin())
  req(predreact()$basin == pending_basin())
  req(finished_subasin_load())
  isolate({
    pending_basin(NULL)
    relaunch_calcul(relaunch_calcul() + 1)
  })
}, priority = -10) # after layer_data() is rebuilt from the new predreact() in server_mont0.R

# id is a row number in dam_layer which changes with the basin, when layer_data()
# is rebuilt the id of selected_dam() are updated from id_original
observeEvent(layer_data(), {
  sel <- selected_dam()
  req(!is.null(sel), nrow(sel) > 0)
  sel$id <- layer_data()$dam_data$id[match(sel$id_original, layer_data()$dam_data$id_original)]
  selected_dam(sel)
})

observeEvent(
  eventExpr = {
    list(input$button_mont2_calcul, relaunch_calcul())
  },
  ignoreInit = TRUE,
  handlerExpr = {
    req(input$tabsetpanel_montepomi == "Scenarios")
    req(finished_subasin_load())
    sel <- selected_dam()
    if (!nrow(sel) > 0) {
      showNotification("Une sélection des ouvrages par click sur la carte ou chargement d'un scénario est nécessaire",
                       type = "error"
      )
    }
    validate(need(nrow(sel) > 0, "Une sélection des ouvrages par click sur la carte ou chargement d'un scénario est nécessaire"))
    # without a sub basin, sous_bassin is "tous" and fn_dataset_model_basin_scenario
    # finds no segment, the sub basin is found from the dams
    if (params()$sous_bassin == "tous") {
      validate(need(!is.null(ui_mont_basin_segments), "ui_mont_basin_segments.Rdata manquant, lancer build/build_ui_mont_basin_segments.R"))
      found <- m_find_subbasin(
        id_original = sel$id_original,
        dam_rios = dam_rios,
        dam_rios_shp = dam_rios_shp,
        basin_segments = ui_mont_basin_segments
      )
      if (length(found$sous_bassins_ouvrages) == 0) {
        showNotification("Les ouvrages sélectionnés ne sont dans aucun des sous-bassins de la liste, choisir un sous-bassin",
                         type = "error", duration = 10
        )
        return()
      }
      if (is.null(found$sous_bassin)) {
        showNotification("Les ouvrages sélectionnés proviennent de différents bassins, veuillez choisir des ouvrages d'un même bassin avant de lancer le calcul",
                         type = "error", duration = 10
        )
        return()
      }
      basin_label <- function(code) paste(names(ui_mont_listbasins)[match(code, ui_mont_listbasins)], collapse = ", ")
      if (length(found$sous_bassins_ouvrages) > 1) {
        showNotification(sprintf("Les ouvrages sont sur plusieurs sous-bassins (%s), le calcul est fait sur le bassin %s et peut être long",
                                 basin_label(found$sous_bassins_ouvrages), basin_label(found$sous_bassin)),
                         type = "warning", duration = 15
        )
      } else {
        showNotification(sprintf("Chargement du sous-bassin %s avant le calcul du scénario", basin_label(found$sous_bassin)),
                         type = "message"
        )
      }
      pending_basin(found$sous_bassin)
      updateSelectizeInput(session, "selectize_bassin", selected = found$sous_bassin)
      return()
    }

    # Uses m_calculate_scenario, a different version from m_calculate_scenario_zero which only calculates the scenario with changes in current dams.
    #  (i.e. unlike in m_calculate_scenario_zero which calculates current scenario and pristine scenario )
    #  # there is a reactive issue there, predreact needs to be that of subbasin
    if (ncol(sel) == 1) {
      showNotification("Format de données du tableau corrompu, vérifier le tableau lors du chargement.",
                       type = "error"
      )
    }
    validate(need(ncol(sel) != 1, "Format de données du tableau corrompu, vérifier le tableau lors du chargement."))
    if (params()$sous_bassin != predreact()$basin) {
      showNotification("Attention le bassin a été changé, recharger le bassin",
                       type = "error"
      )
    }
    validate(need(params()$sous_bassin == predreact()$basin, "Attention le bassin a été changé, recharger le bassin"))
    
    
    # test que tous les ouvrages du tableau appartiennent au sous-bassin
    if (!all(sel$id_original %in% predreact()$resinit$dam_rioss@datadam$id_original)) {
      fautifs <- sel$id_original[!sel$id_original %in% predreact()$resinit$dam_rioss@datadam$id_original]
      fautifs <- paste(fautifs, collapse = ", ")
      basins_id <- match(params()$sous_bassin, ui_mont_listbasins)
      basins_names <- paste(names(ui_mont_listbasins[basins_id]), collapse = " ,")
      showNotification(sprintf("Les ouvrages %s ne sont pas sur le bassin %s", fautifs, basins_names),
                       type = "error"
      )
    }
    show_spinner()
    predscenario <- m_calculate_scenario(
      dam_rios = dam_rios,
      predlist = predreact(),
      params = isolate(params()),
      status,
      tab_scenario = selected_dam(),
      name_scenario = isolate(input$input_table_name)
    )
    

    
    #  A list with predallzero, predactu and predscenario
    #  Layer data is calculated with resinit so dam_layer will be created using resinit
    predreact(predscenario) # replace the reactive dataset with the current scenario
    
    # layer_data and val_mont will be triggered as reactive after change in predreact() #78 rework server part
    
    # this one might be fired twice so I'm removing the possibility to run it when tab in server_mont0 
    val_mont(m_calculate_values_for_box(pred = predreact()$pred,
                                           dam_layer = layer_data()$dam_layer))
    
    if (val_mont()$mean_gain_density_scenario_digits == 0) {
      showNotification("Il n'y a pas de différence avec le scenario actuel, avez vous changé des hauteurs ou des passes ?",
                       type = "warning"
      )
    }
    
   
    list_scenario_temp <- list_scenario()
    if (is.null(list_scenario_temp)) {
      list_scenario(list(scenario_0 = list(name = "current",
                                           pred = predreact()$pred$predactu, 
                                           density = val_mont()$mean_density_actu, 
                                           pred_n = val_mont()$Njuv_actu),
                         #pristine is the first scenario tested in server_mont_1
                         scenario_1 = list(name = "pristine",
                                           pred = predreact()$pred$predallzero,
                                           density = val_mont()$mean_density_allzero, # this is prisine
                                           pred_n = val_mont()$Njuv_allzero  # this is prisine
                         )
      ))
      list_scenario_temp <- list_scenario()
    }
    numero_scenario <- as.numeric(gsub("scenario_", "", names(list_scenario_temp)[length(names(list_scenario_temp))])) + 1 # just adds 1
    # creation d'une liste reactive list_scenario avec les resultats du scenariocurrent, ceux du pristine
    # on y rajoute par itération les noms des scénarios testés, la liste contient aussi la densité actuelle
    # et la densité
    # ....
    
    list_scenario_temp[[paste0("scenario_", numero_scenario)]] <-
      list(
        name = isolate(input$input_table_name),
        pred = predscenario$pred,
        density = val_mont()$mean_density_scenario,
        pred_n = val_mont()$Njuv_scenario
      )
    # Put it back in the reactive variable.
    list_scenario(list_scenario_temp)
    hide_spinner()
  }
)

output$carte_bassin_gain <- renderLeaflet({
  req(finished_subasin_load())
  req(input$tabsetpanel_montepomi == "Scenarios")
  validate(need(input$selectize_bassin != "", "Choisir un bassin"))
  validate(need(!is.null(predreact()$pred$predscenario), "Appuyez sur le bouton calcul"))
  validate(need(!is.null(selected_dam()), "Init"))
  m1 <- m_mapview_river(
    predictions = predreact()$pred$predscenario |>
      filter(presencesaumon != 0),
    rivermap = rn,
    output = input$select_prod_type_mont2,
    dark_mode = input$dark_mode
  )
  m2 <- m_mapview_dam(
    layer. = layer_data()$dam_layer,
    dark_mode = input$dark_mode,
    dam_mode = input$select_dam_mode_mont2,
    tab_scenario = selected_dam()
  )
  
  m3 <- m1 + m2
  if (input$affiche_ouvrage_mont2) m3@map else m1@map
})


output$plotly_gain <- renderPlotly({
  req(input$tabsetpanel_montepomi == "Scenarios")
  validate(need(input$selectize_bassin != "", "Choisir un bassin"))
  validate(need(!is.null(list_scenario()$scenario_2), "Appuyez sur le bouton calcul"))
  # va chercher le dernier scenario
  scenario <- data.frame(
    name = sapply(list_scenario(), function(X) X$name)[c(2, 1, length(list_scenario()))],
    density = sapply(list_scenario(), function(X) X$density)[c(2, 1, length(list_scenario()))],
    number = sapply(list_scenario(), function(X) X$pred_n)[c(2, 1, length(list_scenario()))]
  )
  scenario$name <- factor(scenario$name, levels = scenario$name[order(scenario$number, decreasing = TRUE)])
  plotly_gain(scenario, title = sprintf("Scenario %s", scenario$name[3]), color = I(PRIMARY), dark_mode = input$dark_mode)
})
