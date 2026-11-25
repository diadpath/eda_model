


# basin= "Loire"; repartition="Current";migration="Vilaine";model_missing="TRUE";selected_dam="51a8a2f3-bb07-470a-bff0-581bf71ee241"	
fun_tableau_mortalite_ouvrage <- function(ldeval_layer,
                                          selected_dam = NULL,
                                          espece,
                                          basin,
                                          repartition,
                                          migration, model_missing) {
  table_hpp <- ldeval_layer$mortouvrage_layer %>% st_drop_geometry()
  mortalitytable <- table_hpp %>%
    filter(!is.na(mort_rate)) %>%
    mutate(mode = recode(mode, calculated = "calcul", inputted = "moyenne", .default = NA_character_)) %>%
    arrange(desc(potential_nb_killed)) %>%
    select(
      "num", "op_placename", "id_original", "mort_rate", "net_nb_killed",
      "potential_nb_killed", "mode"
    ) %>%
    rename(
      "Ouvrage" = "op_placename",
      "Code ROE" = "id_original",
      "Taux mort." = "mort_rate",
      "Nb mort net" = "net_nb_killed",
      "Nb mort potentiel" = "potential_nb_killed",
      "Mode" = "mode"
    ) %>%
    DT::datatable(
      rownames = FALSE,
      extensions = "AutoFill",
      # extensions = "Buttons",
      # fillContainer = TRUE, # to be able to fill containers, DT has its own mechanism
      style = "bootstrap", # 2023 will make the table in dark mode
      # selection is a top-level datatable() argument, not a DataTables JS
      # option — it was previously nested inside options=list(...) below,
      # where DT silently ignores it and falls back to its own default
      # ("multiple"). Moved here so single-row selection is actually enforced
      # (downstream panels — turbine table, plots — only support one dam).
      selection = "single",
      options = list(
        # scroller = TRUE,
        # scrollX = TRUE,
        # 							scrollY = "500px",
        # 							#lengthMenu=list(c(-1,5,20,50),c("All","5","20","50")),
        stateSave = TRUE, # for click event in table
        "pagelength" = -1,
        dom = "Blfrtip" # ,
        # 							buttons=list(
        # 									list(extend="excel",
        # 											filename = paste0(espece,"_",basin,"_",repartition,"_", migration,"_", model_missing,"_",Sys.Date())))
      )
    ) %>%
    DT::formatRound(columns = c("Taux mort.", "Nb mort net", "Nb mort potentiel"), digits = c(2, 0, 0)) %>%
    formatStyle("Nb mort net",
      target = "cell",
      background = styleColorBar(range(table_hpp$potential_nb_killed, na.rm = T), I(PRIMARY)),
      color = styleInterval(300, c("black", "white")),
      backgroundSize = "98% 88%",
      backgroundRepeat = "no-repeat",
      backgroundPosition = "center"
    ) %>%
    formatStyle("Nb mort potentiel",
      target = "cell",
      background = styleColorBar(range(table_hpp$potential_nb_killed, na.rm = T), I(SECONDARY)),
      backgroundSize = "98% 88%",
      backgroundRepeat = "no-repeat",
      backgroundPosition = "center"
    )

  if (!is.null(selected_dam)) {
    # id_original can be duplicated (dams with several linked ouvrages/turbines
    # sharing the same parent op_id) — styleEqual() requires unique levels
    selected_id_original <- table_hpp[table_hpp$op_id == selected_dam, "id_original"] %>%
      pull() %>%
      unique()
    levels_id_original <- unique(table_hpp$id_original)
    mortalitytable <- mortalitytable %>%
      formatStyle("Code ROE",
        target = "row",
        backgroundColor = styleEqual(
          levels_id_original,
          ifelse(levels_id_original %in% selected_id_original, I(DANGER), " ")
        )
      )
  }
  mortalitytable
}

eel_mortality_size<-function(
    Dr,
    Q,
    N,
    H,
    QND,
    size,
    typ=c("Kaplan","Francis","Pelton","Ichtyocompatible"))
{
  # --- initial tests -----------------------------------------
  
  typ[is.na(typ)]<-"NA"
  if (! all(typ%in%c("Kaplan","Francis","Pelton","Ichtyocompatible"))) 
    warning(sprintf("typ %s not processed, should be one of 'Kaplan', 'Francis', 'Pelton', 'Ichtyocompatible'", 
            unique( typ[!typ%in%c("Kaplan","Francis","Pelton","Ichtyocompatible")])))
  QND[is.na(QND)]<-"NA"
  if (! all(QND%in%c("QND","QN","ND","NA"))) {
    warning(sprintf("QND %s not processed, should be one of 'QND','QN','ND'", 
            unique(QND[!QND%in%c("QND","QN","ND")])))
  }
  if (size>1) warning("Size >1 : size should be provided in meter")
  # --- Check types -----------------------------------------	
  M <- rep(NA,length(typ))
  indexk <- typ=="Kaplan" & !is.na(typ)
  indexf <- typ=="Francis" & !is.na(typ)
  indexp <- typ=="Pelton" & !is.na(typ)
  indexi <- typ=="Ichtyocompatible" & !is.na(typ)
  
  # --- Kaplan ------------------------------------------------
  idxQND  <-  QND=="QND"
  idxQN  <-  QND=="QN"
  idxND  <-  QND=="ND"
  if (sum(indexk&idxQND)>0) 
    M[indexk&idxQND] <- pmin(100,12.42*size^1.36*Q[indexk&idxQND]^-0.22*Dr[indexk&idxQND]^-0.10*N[indexk&idxQND]^0.49)
  if (sum(indexk&idxQN)>0) 
    M[indexk&idxQN] <- pmin(100,6.59*size^1.63*Q[indexk&idxQN]^-0.24*N[indexk&idxQN]^0.63)
  if (sum(indexk&idxND)>0) 
    M[indexk&idxND] <- pmin(100,4.67*size^1.53*Dr[indexk&idxND]^-0.48*N[indexk&idxND]^0.6)
  # ---  Francis -----------------------------------------------
  if (sum(indexf)>0)
    M[indexf]  <-  
        100*sin((pi/180)*pmin(90,-17.98 + 45.62 *  H[indexf]^0.181 * Dr[indexf]^-0.207 * size^0.224))^2
  # --- Pelton --------------------------------------------------
  if (sum(indexp)>0)
    M[indexp] <- 100
  # --- ichtyocompatible ----------------------------------------
  if (sum(indexi)>0)
    M[indexi] <- 0	
  return(M)
}





turbinetable <-  function(ldeval, selected_dam){
  tablemortalityturbine <- ldeval$tablemortalityturbine
  #cat(nrow(tablemortalityturbine))
  tutu <- tablemortalityturbine %>% dplyr::filter(op_id_pere==selected_dam) %>%
      dplyr::select(type=typ_turbine_calcul,
          Dr=turb_diameter, 
          N=turb_rotation_speed,
          H=turb_hpp_height,
          Q=turb_max_turbine_flow,
          m50cm=1,
          m70cm=1,
          m90cm=1,
          mcurrent=mortality_eel,
          assumptions=typecalca) 
  
  tutu$QND[grepl("3_4",tutu$assumptions)] <- "QND"
  tutu$QND[grepl("3_5",tutu$assumptions)] <- "QN"
  tutu$QND[grepl("3_6",tutu$assumptions)] <- "ND"
  tutu <- tutu %>% 
      mutate(	m50cm=round(eel_mortality_size(Dr,Q,N,H,QND,size=0.5, typ=type),2),
          m70cm=round(eel_mortality_size(Dr,Q,N,H,QND,size=0.7, typ=type),2),
          m90cm=round(eel_mortality_size(Dr,Q,N,H,QND,size=0.9, typ=type),2),
          mcurrent=round(mcurrent,2)
      ) %>% dplyr::select(-QND) %>%
      DT::datatable(
          rownames=FALSE,
          fillContainer = TRUE,
          style = "bootstrap")
  tutu
}

