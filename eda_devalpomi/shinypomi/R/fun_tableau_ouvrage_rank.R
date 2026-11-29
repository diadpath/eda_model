fun_tableau_ouvrage_rank <- function(resinit, selected_dam =NULL, params.){
  # fn_dataset_model ne filtre pas les dernieres annes sur datadam, seulement
  # au moment du calcul de cumul sur le reseau hydrographique.
  # pour le moment je choisis de laisser comme ca et de faire le filtre dans le tableau.
  # Note : la fonction   m_create_dam_layer fait pareil :  inner_join(filter(dam_rios_sub.@datadam,is_latest_period), by = join_by(op_id)) |>
  table_dam <- resinit$dam_rioss@datadam |> 
    filter(is_latest_period) |>
    left_join(
      resinit$dam_rioss@dbeel_view_pass |> 
        filter(species == params.$species) |> 
        select(-all_of(c("id_original", "op_id"))),
      by = join_by(ob_id)
    ) 
  table_dam <- table_dam  |>	
    arrange(desc(pop_gain)) |>
    select(id_original,
           op_placename,
           pop_gain, 
           rank_dist,
           perc_flow, 
           rank,
           po_obstruction_height,
           hpred,
           ouv_avis_tech_global_id,
           ouv_date_avis,
           ouv_conformite_montaison,
           ouv_conformite_devalaison,         
           ouv_commentaire_chute_bdoe,
           ref_commentaire_sous_type_roe,
           h_chute_date_mesure, 
           source_h_chute,ouv_type_evt,                      
           commentaire_maj_h_chute) |>	
    rename(
      "Ouvrage" = "op_placename",
      "Code ROE" = "id_original",
      "Production Juv" = "pop_gain",
      "hauteur" = "po_obstruction_height",
      "Hauteur pred." = "hpred"
    )
    DT::datatable(
      table_dam,
      rownames = FALSE,
      extensions = 'AutoFill',
      #extensions = "Buttons",
      #fillContainer = TRUE, # to be able to fill containers, DT has its own mechanism
      style = "bootstrap", #2023 will make the table in dark mode
      # selection is a top-level datatable() argument, not a DataTables JS
      # option — nested inside options=list(...) DT silently ignores it and
      # falls back to its own default ("multiple"). Moved here so single-row
      # selection is actually enforced (needed for map<->table linking).
      selection = "single",
      options = list(
        #scroller = TRUE,
        #scrollX = TRUE,
        #							scrollY = "500px",
        #							#lengthMenu=list(c(-1,5,20,50),c("All","5","20","50")),
        stateSave = TRUE, # for click event in table
        "pagelength" = -1,
        dom = "Blfrtip"#,
        #							buttons=list(
        #									list(extend="excel",
        #											filename = paste0(espece,"_",basin,"_",repartition,"_", migration,"_", model_missing,"_",Sys.Date())))
      ))     |>
    DT::formatRound(columns = c("Production Juv", "perc_flow", "Hauteur pred."), digits = c(2, 2, 2)) |>
    formatStyle("Production Juv",
      target = "cell",
      background = styleColorBar(range(table_dam$"Production Juv", na.rm = T), I(SECONDARY)),
      color = styleInterval(300, c("black", "grey")),
      backgroundSize = "98% 88%",
      backgroundRepeat = "no-repeat",
      backgroundPosition = "center"
    )
  
  # if (!is.null(selected_dam)){
  #   selected_id_original <- table_hpp[table_hpp$op_id==selected_dam,"id_original"]%>%pull()
  #   mortalitytable <- mortalitytable %>%
  #     formatStyle('Code ROE', target = 'row', 
  #                 backgroundColor = styleEqual(table_hpp$id_original,
  #                                              ifelse(table_hpp$id_original==selected_id_original,I(DANGER),' ')))	 
  #   
  # }
  # mortalitytable
}

