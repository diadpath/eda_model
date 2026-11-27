


fun_tableau_mortalite_ouvrage <- function(ldeval_layer, selected_dam = NULL, espece, basin, repartition, migration, model_missing) {
  table_hpp <- ldeval_layer$mortouvrage_layer |> st_drop_geometry()
  mortalitytable <- table_hpp |>
    filter(!is.na(mort_rate)) |>
    mutate(mode = recode(mode, calculated = "calcul", inputted = "moyenne", .default = NA_character_)) |>
    arrange(desc(potential_nb_killed)) |>
    select(
      "num", "op_placename", "id_original", "mort_rate", "net_nb_killed",
      "potential_nb_killed", "mode"
    ) |>
    rename(
      "Ouvrage" = "op_placename",
      "Code ROE" = "id_original",
      "Taux mort." = "mort_rate",
      "Nb mort net" = "net_nb_killed",
      "Nb mort potentiel" = "potential_nb_killed",
      "Mode" = "mode"
    ) |>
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
    ) |>
    DT::formatRound(columns = c("Taux mort.", "Nb mort net", "Nb mort potentiel"), digits = c(2, 0, 0)) |>
    formatStyle("Nb mort net",
      target = "cell",
      background = styleColorBar(range(table_hpp$potential_nb_killed, na.rm = T), I(PRIMARY)),
      color = styleInterval(300, c("black", "white")),
      backgroundSize = "98% 88%",
      backgroundRepeat = "no-repeat",
      backgroundPosition = "center"
    ) |>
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
    selected_id_original <- table_hpp[table_hpp$op_id == selected_dam, "id_original"] |>
      pull() |>
      unique()
    levels_id_original <- unique(table_hpp$id_original)
    mortalitytable <- mortalitytable |>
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

eel_mortality_size <- function(
  Dr,
  Q,
  N,
  H,
  QND,
  size,
  typ = c("Kaplan", "Francis", "Pelton", "Ichtyocompatible")
) {
  # --- initial tests -----------------------------------------

  typ[is.na(typ)] <- "NA"
  if (!all(typ %in% c("Kaplan", "Francis", "Pelton", "Ichtyocompatible"))) {
    warning(sprintf(
      "typ %s not processed, should be one of 'Kaplan', 'Francis', 'Pelton', 'Ichtyocompatible'",
      unique(typ[!typ %in% c("Kaplan", "Francis", "Pelton", "Ichtyocompatible")])
    ))
  }
  QND[is.na(QND)] <- "NA"
  if (!all(QND %in% c("QND", "QN", "ND", "NA"))) {
    warning(sprintf(
      "QND %s not processed, should be one of 'QND','QN','ND'",
      unique(QND[!QND %in% c("QND", "QN", "ND")])
    ))
  }
  if (size > 1) warning("Size >1 : size should be provided in meter")
  # --- Check types -----------------------------------------
  M <- rep(NA, length(typ))
  indexk <- typ == "Kaplan" & !is.na(typ)
  indexf <- typ == "Francis" & !is.na(typ)
  indexp <- typ == "Pelton" & !is.na(typ)
  indexi <- typ == "Ichtyocompatible" & !is.na(typ)

  # --- Kaplan ------------------------------------------------
  idxQND <- QND == "QND"
  idxQN <- QND == "QN"
  idxND <- QND == "ND"
  if (sum(indexk & idxQND) > 0) {
    M[indexk & idxQND] <- pmin(100, 12.42 * size^1.36 * Q[indexk & idxQND]^-0.22 * Dr[indexk & idxQND]^-0.10 * N[indexk & idxQND]^0.49)
  }
  if (sum(indexk & idxQN) > 0) {
    M[indexk & idxQN] <- pmin(100, 6.59 * size^1.63 * Q[indexk & idxQN]^-0.24 * N[indexk & idxQN]^0.63)
  }
  if (sum(indexk & idxND) > 0) {
    M[indexk & idxND] <- pmin(100, 4.67 * size^1.53 * Dr[indexk & idxND]^-0.48 * N[indexk & idxND]^0.6)
  }
  # ---  Francis -----------------------------------------------
  if (sum(indexf) > 0) {
    M[indexf] <-
      100 * sin((pi / 180) * pmin(90, -17.98 + 45.62 * H[indexf]^0.181 * Dr[indexf]^-0.207 * size^0.224))^2
  }
  # --- Pelton --------------------------------------------------
  if (sum(indexp) > 0) {
    M[indexp] <- 100
  }
  # --- ichtyocompatible ----------------------------------------
  if (sum(indexi) > 0) {
    M[indexi] <- 0
  }
  return(M)
}





turbinetable <- function(ldeval, selected_dam, species) {
  tablemortalityturbine <- ldeval$tablemortalityturbine
  # cat(nrow(tablemortalityturbine))
  if (species == "eel"){
  tutu <- tablemortalityturbine |>
    dplyr::filter(op_id_pere == selected_dam) |>
    dplyr::select(
      type = typ_turbine_calcul,
      Dr = turb_diameter,
      N = turb_rotation_speed,
      H = turb_hpp_height,
      Q = turb_max_turbine_flow,
      m50cm = 1,
      m70cm = 1,
      m90cm = 1,
      mcurrent = mortality_eel,
      assumptions = typecalca,
      formula = ref_formula_ang)
    
  tutu$QND[grepl("3_4", tutu$assumptions)] <- "QND"
  tutu$QND[grepl("3_5", tutu$assumptions)] <- "QN"
  tutu$QND[grepl("3_6", tutu$assumptions)] <- "ND"
  tutu <- tutu |>
    mutate(
      m50cm = round(eel_mortality_size(Dr = Dr, Q = Q, N = N, H = H, QND = QND, size = 0.5, typ = type), 2),
      m70cm = round(eel_mortality_size(Dr = Dr, Q = Q, N = N, H = H, QND = QND, size = 0.5, typ = type), 2),
      m90cm = round(eel_mortality_size(Dr = Dr, Q = Q, N = N, H = H, QND = QND, size = 0.5, typ = type), 2),
      mcurrent = round(mcurrent, 2),
      Dr <- round(Dr,2)
    ) |>
    dplyr::select(-QND) |>
    DT::datatable(
      rownames = FALSE,
      fillContainer = TRUE,
      class = "compact cell-border stripe",
      options = list (
        dom = "t"
      ),
      style = "bootstrap"
    )
  return(tutu)
  } else { # species = Salmon
    tutu <- tablemortalityturbine |>
      dplyr::filter(op_id_pere == selected_dam) |>
      mutate(        
        m15cm = 1,
        m18cm = 1) |>
      dplyr::select(
        type = typ_turbine_calcul,
        nbblade = turb_nb_blades,
        Dr = diameter_mc,
        N = turb_rotation_speed,
        H = turb_hpp_height,
        Q = q_max_q_equipement,
        m15cm,
        m18cm,
        mcurrent = mortality_smolt,
        assumptions = typecalcs,
        formula = ref_formula_sat)
    
# Warning due to "other" turbine type
tutu <-  suppressWarnings(tutu |>
  mutate(
    m15cm = round(smolt_mortality_size(size = 0.15, Dr = Dr, nbblade = nbblade, H = H, N = N, Q = Q, typ = type), 2),
    m18cm = round(smolt_mortality_size(size = 0.18, Dr = Dr, nbblade = nbblade, H = H, N = N, Q = Q, typ = type), 2),
    mcurrent = round(mcurrent, 2),
    Dr <- round(Dr,2)
  ) |>
  DT::datatable(
    class = "compact cell-border stripe",
    rownames = FALSE,
    fillContainer = TRUE,
    options = list (
      dom = "t"
    ),
    style = "bootstrap"
  ))
return(tutu)
    
  }
}

turbineassumptiontable <- function(ldeval, selected_dam, species = c("eel", "sat")) {
  species <- match.arg(species)
  tablemortalityturbine <- ldeval$tablemortalityturbine
  tutu <- tablemortalityturbine |>
    dplyr::filter(op_id_pere == selected_dam) 
 
  typecalc <- ifelse(species == "eel", "typecalca", "typecalcs")
  ref_formula <- ifelse(species == "eel", "ref_formula_ang", "ref_formula_sat")
  
  # data on calculation are stored in a list separated by & and _ for sub_types
  # theses lines take them in a table
  # object <- turb_rios
  
  suppressWarnings(tmt <- 
    tutu |>
      select(typecalc = all_of(typecalc),
             typ_turbine_calcul, 
             ref_formula = all_of(ref_formula)) |>
      separate_wider_delim(cols = typecalc, 
                           delim = "&", 
                           names = c("calc", "hyp", "formula"),
                           too_few = "align_start") |>
      separate_wider_delim(cols = "hyp", 
                           delim = "+",
                           names = c("hyp1", "hyp2", "hyp3", "hyp4"),
                           too_few = "align_start")
  )
  
  # Vectors to qualify data
  # 1= (full) all data are available for calculations
  # 2= (supplementary assumption)
  # 2_1 equiment_flow, assumption the turbines have equal flow and turbine flow missing is replaced by hpp max turbine flow
  # 2_2 blades if the number of blades is not there add missing blades
  # 2_3 missing equipment flow (for the moment this is no longer used)
  # 2_4 Calculation of turbine diameter (From Rotation speed and Q)
  # 2_5 Calculation of turbine diameter (From Q)
  # 2_6 Dam_height (not present in HPP table => collected at dam level)
  # 2_7 Rotation speed Francis
  # 2_8 Diameter Francis
  # 3= Formula used
  # 3_1 applied formula calculation according to .formulek (kaplan) (default is "Larinier_Travade_2002") check  hpp_turb[, "ref_formula_sat"]
  # 3_2 applied formula calculation according to .formulef (francis (default is"Tomanova_2023_QHL")  check  hpp_turb[, "ref_formula_sat"]
  # 3_3 Default for Pelton or VLH 
  # 3_4 =  QND  Eel mortalities Gomes and larinier 2008
  # 3_5 =  QN  Eel mortalities Gomes and larinier 2008
  # 3_7 =  ND  Eel mortalities Gomes and larinier 2008
  # 3_8 =  Taux de mortalite pour les Pelton ou Ichtyocompatibles
  # 4= (Mean.) Average all types : we don't know the type of turbines
  # Average values kaplan 4_1
  # Average values francis 4_2
  # Average values All 4_3
  # 5 Fine grid
  
  # Calculation ---------------
  # les Typa1 et Typa5 are full type Typa2-3-4 correspond always to sub-type
  # first separation according to full calculation, calculation with hyp, 
  # extrapolation (Mean)
  if (any(!tmt$calc %in% c("2","3","4","5"))) {
    stop("Unexpected value in calc, it this error happens it means that in the
    first part of column typcalca (eel) or typcalcs (salmon) you have another
         value than 2,3,4 or 5, the calculation is stopped as this probably
         indicates a bug when building data using update_code in turbine_mortality
         method")
  }
  tmt$calc <- replace_values(tmt$calc,
                             from = c("2", "3", "4", "5"),
                             to = c("Hyp", "Full", "Mean", "Grid"))
  
  # hypotheses ------------
  # 
  # typa1 (first column)
  fn_test <- function(data, lab = "2_1"){
    test <- data$hyp1 == lab | 
      data$hyp2 == lab | 
      data$hyp3 == lab | 
      data$hyp4 == lab
    test[is.na(test)] <- FALSE
    return(test)
  }
  tmt$H_Q_turb <- FALSE
  tmt$H_Q_turb[fn_test(tmt,"2_1")] <- TRUE
  tmt$H_Nb_pal <- FALSE
  tmt$H_Nb_pal[fn_test(tmt,"2_2")] <- TRUE
  # 2_3 currently does not exist 
  tmt$H_Diam <- FALSE
  tmt$H_Diam[fn_test(tmt,"2_4")] <- TRUE
  tmt$H_Diam[fn_test(tmt,"2_5")] <- TRUE
  tmt$H_Diam[fn_test(tmt,"2_8")] <- TRUE
  tmt$H_H <- FALSE
  tmt$H_H[fn_test(tmt,"2_6")] <- TRUE 
  tmt$H_Vit_rot <- FALSE
  tmt$H_Vit_rot[fn_test(tmt,"2_7")] <- TRUE
  
  # formula -----------------
  # 3_1 applied formula calculation according to .formulek (kaplan) (default is "Larinier_Travade_2002") check  hpp_turb[, "ref_formula_sat"]
  # 3_2 applied formula calculation according to .formulef (francis (default is"Tomanova_2023_QHL")  check  hpp_turb[, "ref_formula_sat"]
  # 3_3 Default for Pelton or VLH 
  # note we don't use it, instead we use the content of ref_formula
  tmt$formula <- NA
  tmt$formula[tmt$formula == "4_1"] <- "M_Kaplan"
  tmt$formula[tmt$formula == "4_2"] <- "M_Francis"
  tmt$formula[tmt$formula == "4_3"] <- "M_All" 
  tmt$formula[tmt$formula == "3_1"] <- "Default Kaplan eel" 
  tmt$formula[tmt$formula == "3_2"] <- "Default Francis eel" 
  tmt$formula[tmt$formula == "3_3"] <- "Default Pelton or VLH eel" 
  tmt$formula[tmt$formula == "3_4"] <- "Kaplan(QND) salmon"
  tmt$formula[tmt$formula == "3_7"] <- "Francis F salmon"
  tmt$formula[tmt$formula == "3_8"] <- "Default Pelton or VLH salmon"
  
  
  header <- withTags(
    table(
      thead(
        tr(
          th(colspan = 3, "Formule turbines"),
          th(colspan = 5, "Hypothèses")
        ),
        tr(
          lapply(c("Type", "Calcul",  "Formule", "Débit", "Nb pales", "Diamètre", "Hauteur", "Vit. Rot."), th)
        )
      )
    )
  )
  
  hyp <- tmt |>
    select(
      typ_turbine_calcul, calc, ref_formula, H_Q_turb, H_Nb_pal, H_Diam, H_H,
      H_Vit_rot
    ) |>
    rename(Type = typ_turbine_calcul,
           Calcul = calc,
           Formule = ref_formula,
           "Débit" = H_Q_turb,
           "Nb pales" =  H_Nb_pal,
           Diamètre = H_Diam,
           Hauteur =  H_H,
           "Vit. Rot." =H_Vit_rot 
    ) |>
    DT::datatable(
      rownames = FALSE,
      fillContainer = TRUE,
      style = "bootstrap",
      container = header,
      escape = FALSE,
      options = list(
        dom = "t",
        columnDefs = list(
          list(
            targets = c(3,4,5,6,7),
            render = JS(
              "function(data, type, row) {
                 if (type === 'display') {
                   return data === true || data === 'true'
                     ? '<span style=\"color:green\">✓</span>'
                     : '<span style=\"color:red\">✗</span>';
                 }
                 return data;
               }"
            )
          )
        )
      )
    )
  
  return(hyp)
  
}

