# functions to tidyup dataset and help with models


fun_bv <- function(data) {
  # noms à chercher soit dans name soit dans basin
  # use this to search in code unique(rna$basin)[grep("\\[L",unique(rna$basin))] # nolint
  
  corresp <- tibble::tribble(
    ~pattern, ~replacement, ~column,
    "[J00]", "COUESNON", "name",
    "[J01]", "COUESNON", "name",
    "[J02]", "COUESNON", "name",
    #      "[J06]","RANCE","name",
    #      "[J07]","RANCE","name",
    #      "[J08]","RANCE","name",
    "[J0]", "COTIERS", "basin",
    "[J15]", "GOUET", "name",
    "[J17]", "TRIEUX", "name",
    "[J18]", "LEFF", "name",
    "[J19]", "TRIEUX", "name",
    "[J1]", "COTIERS", "basin",
    "[J20]", "JAUDY", "name",
    "[J22]", "LEGUER", "name",
    "[J24]", "DOURON", "name",
    "[J2]", "COTIERS", "basin",
    "[J34]", "ELORN", "name",
    "[J36]", "AULNE", "name",
    "[J38]", "AULNE", "name",
    "[J3]", "COTIERS", "basin",
    "[J42]", "ODET", "name",
    "[J44]", "ODET", "name",
    "[J47]", "ELLE ISOLE", "name",
    "[J48]", "ELLE ISOLE", "name",
    "[J49]", "ELLE ISOLE", "name",
    "[J4]", "COTIERS", "basin",
    "[J5]", "BLAVET", "basin",
    "[J6]", "COTIERS", "basin",
    "[J7]", "VILAINE", "basin",
    "[J8]", "OUST", "basin",
    "[J9]", "VILAINE", "basin",
    "[L0]", "VIENNE", "basin",
    "[L1]", "VIENNE", "basin",
    "[L2]", "VIENNE", "basin",
    "[L3]", "VIENNE", "basin",
    "[L4]", "CREUSE", "basin",
    "[L5]", "GARTEMPE", "basin",
    "[L6]", "CREUSE", "basin",
    "[L7]", "VIENNE", "basin",
    "[L8]", "LOIRE", "basin",
    "[L9]", "LOIRE", "basin",
    "[K0]", "LOIRE", "basin",
    "[K12]", "ARROUX", "name",
    "[K13]", "ARROUX", "name",
    "[K1]", "LOIRE", "basin",
    "[K28]", "DORE", "name",
    "[K29]", "DORE", "name",
    "[K25]", "ALAGNON", "name",
    "[K2]", "ALLIER", "basin",
    "[K33]", "SIOULE", "name",
    "[K3]", "ALLIER", "basin",
    "[K4]", "LOIRE", "basin",
    "[K5]", "CHER", "basin",
    "[K6]", "CHER", "basin",
    "[K7]", "INDRE", "basin",
    "[M0]", "MAINE", "basin",
    "[M1]", "MAINE", "basin",
    "[M2]", "MAINE", "basin",
    "[M3]", "MAINE", "basin",
    "[M4]", "MAINE", "basin",
    "[M5]", "LOIRE", "basin",
    "[M8]", "LOIRE", "basin",
    "[M6]", "LOIRE", "basin",
    "[M7]", "SEVRE NANTAISE", "basin"
  )
  
  
  data$idbverr <- NA
  fn_replace <- function(pattern, replacement, column, .data) {
    if (class(.data)[1] == "sf") {
      .data[grepl(pattern, sf::st_drop_geometry(.data[, column]) %>% dplyr::pull(), fixed = TRUE) &
              is.na(.data$idbverr), "idbverr"] <- replacement
    } else {
      .data[grepl(pattern, .data[, column], fixed = TRUE) &
              is.na(.data$idbverr), "idbverr"] <- replacement
    }
    .data
  }
  for (i in 1:nrow(corresp)) {
    data <- fn_replace(
      pattern = corresp$pattern[i],
      replacement = corresp$replacement[i],
      column = corresp$column[i],
      .data = data
    )
  }
  
  return(data)
}


# this function is used to convert code in the shiny app (sat, eel)
# to the names used in dbeel_view_pass
convert_code_to_species <- function(code){
  case_when(code == "sat" ~ "saumon",
            code == "eel" ~ "anguille",
            code == "ala" ~ "alose",
            code == "lpm" ~ "lamproie",
            .default = "STOP THIS IS WRONG")
}

pdev <- function(mod) {
  (mod$null.deviance - mod$deviance) / mod$null.deviance
}


fn_pourc_deviance <- function(mod) {
  d <- drop1(mod, test = "LRT") %>% arrange(Deviance)
  # meilleure variable = cs_height_10_pco30
  d$variable <- rownames(d)
  d$dev_nulle <- mod$null.deviance
  d$dev_none <- deviance(mod)
  d$pdev <- (d$dev_nulle - d$Deviance) / d$dev_nulle
  d$dev_var_pourc <- d$pdev[1] - d$pdev
  d
}

fn_quadratique <- function(vec, interaction = NULL, usepoly = FALSE) {
  stopifnot(is.character(vec))
  if (usepoly) {
    if (!is.null(interaction)) {
      vec2 <- stringr::str_c("poly(", vec, ",2)*", interaction)
    } else {
      vec2 <- stringr::str_c("poly(", vec, ",2)")
    }
  } else {
    if (!is.null(interaction)) {
      vec2 <- stringr::str_c(
        vec, "*", interaction,
        "+", str_c("I(", vec, "^2)*", interaction)
      )
    } else {
      vec2 <- stringr::str_c(vec, "+", str_c("I(", vec, "^2)"))
    }
  }
  return(vec2)
}

# This function can be launched from fn_dataset_model or
# fn_dataset_model_basin_scenario, where a subselection of basin is made,
# and a scenario is launched.
# NOTE : basin null when this function is launched from fn_dataset_model_basin_scenario
# As it joins dam_rios.@data which is already diminished
fn_dataset_model_format <- function(rna.,
                                    basin. = NULL,
                                    dam_rios.,
                                    year.,
                                    species.,
                                    var.) {
  if (is.null(basin.)) {
    dataset <- rna. %>%
      inner_join(
        dam_rios.@data %>%
          dplyr::select(idsegment, !!!var.),
        by = c("idsegment" = "idsegment")
      ) %>%
      mutate(annee = year.) %>%
      fun_bv()
  } else {
    dataset <- rna. %>%
      inner_join(basin., by = "seaidsegment") %>%
      left_join(
        dam_rios.@data %>%
          dplyr::select(idsegment, starts_with("cs_height")),
        by = c("idsegment" = "idsegment")
      ) %>%
      mutate(annee = year.) %>%
      fun_bv()
  }
  # we need a spatial query so we need the geom
  dataset <- dataset %>% mutate_if(is.character, as.factor)
  dataset$cl_annee <- as.factor(dataset$annee)
  dataset$cl_emu <- as.factor(dataset$emu)
  dataset$cl_idbverr <- as.factor(dataset$idbverr)
  dataset$cl_geol_type <- as.factor(dataset$geol_type)
  if (species. == "anguille") {
    dataset$ef_fishingmethod <- as.factor("com")
    dataset$ef_wetted_area <- 600
  }
  nas <- dataset %>% purrr::map_dbl(.f = ~ sum(is.na(.)))
  cat("Column with na\n")
  print(nas[nas > 0])
  cat("those lines will be removed from dataset\n")
  # TODO VERIF HERE
  dataset <- dataset[complete.cases(dataset), ]
  dataset$lriverwidth <- log(dataset$riverwidth)
  dataset$medianflowm3ps[dataset$medianflowm3ps == 0] <- 0.001
  dataset$lmedianflowm3ps <- log(dataset$medianflowm3ps)
  dataset$lQ <- dataset$lmedianflowm3ps
  dataset$l_slope <- log(dataset$slope + 1)
  dataset$sqrtslope <- sqrt(dataset$slope) # TODO CHANGE MODEL
  
  cat(sprintf("dataset has %s lines \n", nrow(dataset)))
  dataset$lriverwidth[dataset$riverwidth == 0] <-
    log(dataset$riverwidth + 0.001)[dataset$riverwidth == 0]
  
  inf <- dataset %>% purrr::map_dbl(.f = ~ sum(is.infinite(.)))
  if (sum(inf) > 0) {
    cat("Column with infinite\n")
    print(inf[inf > 0])
  }
  return(dataset)
}




# function to create the dataset
# runs the cumulated impact
# plus loads or reloads rn, rna, basin
# note : asssigns the content of .dam_rios and .rrp in
# global environment
fn_dataset_model <- function(
    .species = "sat",
    .path = ddatawd,
    .con = con,
    .year = 2022,
    .dam_rios = "dam_rios", # dam_rios
    .rrp = "rrp",
    .reload = FALSE,
    .var = NULL) {
  # Generate data
  if (!file.exists(file.path(.path, "rna.Rdata")) ||
      !file.exists(file.path(.path, "rn.Rdata")) ||
      .reload) {
    rna <- dbGetQuery(.con, "SELECT idsegment, seaidsegment, issea,
            altitudem, distanceseam, distancesourcem, medianflowm3ps,
            basin, riverwidthm,
            temperature, temperaturejan, temperaturejul, wettedsurfacem2,
            wettedsurfaceotherm2, lengthriverm, emu, slope, name,
            presencesaumon, region, geol_type
            FROM france.rn_rna_rns WHERE emu in ('FR_Bret','FR_Loir'); ")
    rn <- read_sf(.con, query = "SELECT idsegment, geom from france.rn_rna
       WHERE emu in ('FR_Bret','FR_Loir');")
    save(rna, file = file.path(.path, "rna.Rdata"))
    save(rn, file = file.path(.path, "rn.Rdata"))
  } else {
    load(file.path(.path, "rna.Rdata"))
    load(file.path(.path, "rn.Rdata"))
  }
  
  # on cherche les noms de bassins pour jointure avec rna
  if (!file.exists(file.path(.path, "basin.Rdata")) | .reload) {
    basin <- dbGetQuery(
      .con,
      "SELECT seaidsegment,name_basin
            FROM eda_gerem.assoc_dbeel_rivers"
    )
    save(basin, file = file.path(.path, "basin.Rdata"))
  } else {
    load(file.path(.path, "basin.Rdata"))
  }
  
  
  
  if (.reload) {
    if (!file.exists(file.path(ddatawd, paste0(.dam_rios, ".Rdata")))) {
      stop("object .dam_rios missing, have you run copydata ?")
    } else {
      load(file.path(ddatawd, paste0(.dam_rios, ".Rdata")))
    }
    dam_rios <- get(.dam_rios)
    dam_rios <<- dam_rios
    if (!file.exists(file.path(ddatawd, paste0(.rrp, ".Rdata")))) {
      stop("object .rrp missing, have you run copydata ?")
    } else {
      load(file.path(ddatawd, paste0(.rrp, ".Rdata")))
    }
    rrp <- get(.rrp)
    rrp <<- rrp
    
    ll <- mapply(cumulated_dam_impact2,
                 year = .year,
                 MoreArgs = list(
                   object = dam_rios,
                   predicted_height = rrp,
                   pass = dam_rios@dbeel_view_pass,
                   sps = .species,
                   var = .var
                 )
    )
    # currently we run with only one year,
    # but the script is able to handle several
    # years see dam_montepomi.Rmd in edamodel/eda2.3/report/montepomi
    dam_rios@data <- bind_rows(lapply(ll, function(X) X@data))
    save(dam_rios,
         file = file.path(
           .path,
           str_c(.species, "_", .dam_rios, "_2022.Rdata")
         )
    )
  } else {
    # chargement des données de cumul d'ouvrage chargées précedemment
    load(file = file.path(.path, str_c(.species, "_", .dam_rios, "_2022.Rdata")))
  }
  dataset <- fn_dataset_model_format(
    rna. = rna,
    basin. = basin,
    dam_rios. = dam_rios,
    year. = .year,
    species. = .species,
    var. = .var
  )
  return(dataset)
}

#  .dataset <- dataset
#  .path <- ddatawd
#  .sub_basin <- NULL
#  .year <- params$year
#  .species <- params$species
#  .model_delta <- model_delta
#  .model_gamma <- model_gamma
#  .model_habitat <- model_habitat
#  .scenario=params$scenario
# .sub_basin = 'FR212340' # Vilaine
predict_dam_effect <- function(
    .dataset,
    .path = ddatawd,
    .year = 2022,
    .species = "sat",
    .model_delta = NULL,
    .model_gamma = NULL,
    .model_habitat = NULL,
    .scenario = NULL) {
  # model_delta --------------------
  .dataset$pred_delta <- predict(.model_delta,
                                 type = "response",
                                 newdata = .dataset
  )
  # model_gamma --------------------
  
  existing_basins <- .model_gamma$xlevels$cl_idbverr
  new_basins <- unique(as.character(.dataset$cl_idbverr))
  which_missing <- !new_basins %in% existing_basins
  new_basins_missing <- c(new_basins[which_missing], "LOIRE")
  cat(sprintf("New bassins set to 'COUESNON' : %s \n", paste(new_basins_missing, collapse = ",")))
  .dataset$cl_idbverr <- as.character(.dataset$cl_idbverr)
  .dataset$cl_idbverr[.dataset$cl_idbverr %in% new_basins_missing] <-
    "COUESNON"
  .dataset$cl_idbverr <- as.factor(.dataset$cl_idbverr)
  
  # et ouais qui l'eut cru, on admet le concept pour l'instant peut etre ameliorer pour manager
  # la susceptibilite des lieriens...
  .dataset$pred_gamma <- predict(.model_gamma,
                                 type = "response",
                                 newdata = .dataset
  )
  
  # model habitat ------------------
  .dataset <- .dataset[.dataset$region != "COTIERS VENDEENS", ]
  .dataset_habitat <- .dataset %>%
    select(
      idsegment,
      lQ,
      sqrtslope,
      region,
      cl_idbverr,
      wettedsurfacem2,
      presencesaumon
    ) %>%
    mutate(
      region = toupper(as.character(region)),
      region = as.factor(region)
    )
  
  #  if (.species == "sat") {
  #    # TODO voir si necessaire
  #    newserr1 <- newserr %>% filter(presencesaumon == 1)
  #  } else {
  #    stop("TODO")
  #  }
  # DEV LATER PRESENCE HISTORIQUE
  # newserr2 <- newserr %>% filter(presencesaumon == 1 | presencesaumon == 2)
  # note cannot allow new level on fixed effect allow_new_level = TRUE
  tidy_epred_idsegment <- .model_habitat %>%
    epred_draws(
      newdata = .dataset_habitat
    )
  #  tidy_epred2 <- .model_habitat %>%
  #    epred_draws(
  #      newdata = newserr2)
  #  if (.scenario == "actuel") {
  #    tidy_epred_idsegment <- tidy_epred1
  #  } else {
  #    tidy_epred_idsegment <- tidy_epred2
  #  }
  
  # we are joining the long dataset (4000 values per idsegment) to the river dataset
  
  tidy_epred_idsegment_final <- .dataset %>%
    select(idsegment, cl_idbverr, pred_delta, pred_gamma) %>%
    inner_join(tidy_epred_idsegment, by = c("idsegment", "cl_idbverr")) %>%
    mutate(
      pred_habitat = .epred,
      n = pred_delta * pred_gamma * pred_habitat * wettedsurfacem2 / 100
    ) %>%
    group_by(region, idsegment, cl_idbverr, presencesaumon) %>%
    summarize(
      pred_delta = first(pred_delta),
      pred_gamma = first(pred_gamma),
      pred_habitat = median(pred_habitat),
      pred_n = median(n),
      sd_n = sd(n),
      q25_n = quantile(n, 0.25, na.rm = TRUE),
      q75_n = quantile(n, 0.75, na.rm = TRUE)
    ) %>%
    mutate(density = pred_delta * pred_gamma / 100)
}

# params$sous_bassin = "FR212340"
# params$sous_bassin = "FR219530" # Allier
# .sub_basin <- c("FR232538", "FR226479")
# function to create the dataset using both
# filter to the basin and passing a table with new dam hypotheses `.tab_scenario`for pass and height and rrp the predicted height

#' this function uses the dam_rios and rrp from globalenv unless .reload
#' is TRUE, then it will load datawd, .dam_rios
fn_dataset_model_basin_scenario <- function(
    .species = "sat",
    .path = ddatawd,
    .con = con,
    .year = 2022,
    .sub_basin = NULL,
    .tab_scenario = NULL,
    .var = NULL,
    .dam_rios="dam_rios",
    .rrp="rrp",
    .reload =FALSE) {
  # chargement rn et rna
  if (!file.exists(file.path(.path, "rna.Rdata")) ||
      !file.exists(file.path(.path, "rn.Rdata"))
  ) {
    stop("rn, and rna should have been loaded to Rdata while running fun_dataset_model,
        run fn_dataset_model first")
  } else {
    load(file.path(.path, "rna.Rdata"))
    load(file.path(.path, "rn.Rdata"))
  }
  
  if (.reload) {
    if (!file.exists(file.path(ddatawd, paste0(.dam_rios, ".Rdata")))) {
      stop("object .dam_rios missing, have you run copydata ?")
    } else {
      load(file.path(ddatawd, paste0(.dam_rios, ".Rdata")))
    }
    dam_rios <- get(.dam_rios)
    dam_rios <<- dam_rios
    if (!file.exists(file.path(ddatawd, paste0(.rrp, ".Rdata")))) {
      stop("object .rrp missing, have you run copydata ?")
    } else {
      load(file.path(ddatawd, paste0(.rrp, ".Rdata")))
    }
    rrp <- get(.rrp)
  }
  
  # chargement du sous bassin
  ## test pour voir si l'idsegment du .sub_basin est un seaidsegment
  if (!is.null(.sub_basin)){
    issea <- dbGetQuery(
      conn= .con,
      glue_sql("SELECT issea from france.rn
            where idsegment IN ({vals*})",
               vals = .sub_basin,
               .con = .con
      )
    )
    # if only one of the basin is at sea, then load all basin otherwise
    # just select seaidsegments
    
    issea <- all(issea)
    # TODO download these tables to speed up process
    # check indexes to speed up queries
    if (issea) {
      idsegment <- dbGetQuery(
        conn = .con,
        glue_sql("SELECT idsegment
            FROM france.rn
            where seaidsegment IN ({vals*})",
                 vals = .sub_basin,
                 .con = .con
        )
      )
      idsegment <- idsegment$idsegment
    } else {
      idsegment <- tibble()
      seaidsegment <- vector()
      for (sub in 1:length(.sub_basin)) {
        idsegmentup <- dbGetQuery(
          .con,
          glue_sql("SELECT * from france.upstream_segments_rn({the_sub_basin})
            ",
                   the_sub_basin = .sub_basin[sub],
                   .con = .con
          )
        )
        idsegment <- bind_rows(idsegment, idsegmentup)
        idsegmentdown <- dbGetQuery(
          .con,
          glue_sql("SELECT * FROM dbeel_rivers.downstream_segments_rn({the_sub_basin})
            ",
                   the_sub_basin = .sub_basin[sub],
                   .con = .con
          )
        )
        
        idsegment <- bind_rows(idsegment, idsegmentdown)
      }
      idsegment <- idsegment %>%
        rename("idsegment" = "_idsegment") %>%
        distinct(idsegment) %>%
        pull(idsegment)
    } # end issea
    
    
    # filtration des ouvrage, idsegment, et idsegments aval sur le sous bassin
    # dam_rioss (dam_rios with subbasin and possibly scenario)
    dam_rioss <- dam_rios
    dam_rioss@data <- dam_rioss@data[dam_rioss@data$idsegment %in% idsegment, ]
    dam_rioss@dam_rn_dwn <- dam_rioss@dam_rn_dwn[
      dam_rioss@dam_rn_dwn$idsegmentsource %in% dam_rioss@data$idsegment,
    ]
    dam_rioss@datadam <- dam_rioss@datadam[dam_rioss@datadam$op_id %in% dam_rioss@dam_rn_dwn$op_id, ]
    dam_rioss@datadam <- dam_rioss@datadam %>%
      filter(strptime(str_c(.year, "-01-01"), format = "%Y-%m-%d")
             %within% interval(start = as.POSIXlt(ob_starting_date), end = as.POSIXlt(ob_ending_date)) &
               (strptime(str_c(.year, "-01-01"), format = "%Y-%m-%d") != as.POSIXlt(ob_ending_date))) # 26226
    dam_rioss@dbeel_view_pass <- dam_rioss@dbeel_view_pass |>
      filter(species == convert_code_to_species(.species))
    # here we need to replace the values of height and pass
    # they will be in a new column named po_obstruction_height_new
    # the old ones will be in po_obstruction_heigth_old
    rrps <- rrp[rrp$ob_id %in% dam_rioss@datadam$ob_id, ]
  } else {
    message(".sub_basin is null, calculation on the whole basin")
    dam_rioss <- dam_rios
    rrps <- rrp
  }
  
  if (!is.null(.tab_scenario)) {
    # la valeur venant de .tab_senario devient po_obstruction_height_new
    dam_rioss@datadam <- left_join(dam_rioss@datadam,
                                   .tab_scenario %>%
                                     select(id_original, po_obstruction_height) %>%
                                     rename(po_obstruction_height_new = po_obstruction_height),
                                   by = join_by(id_original)
    ) %>%
      # l'ancienne valeur devient po_obstruction_height_old
      # et je ne change que les valeurs qui viennent de .tab_scenario
      mutate(
        po_obstruction_height_old = po_obstruction_height,
        po_obstruction_height = case_when(is.na(po_obstruction_height_new) ~ po_obstruction_height_old,
                                          .default = po_obstruction_height_new)
      )
    # this one is for predicted data, when we say that hpred (which is produced)
    # for missing data is now po_obstruction_height.
    # If theres is no new dam coming from .tab_scenario, then 
    # we need to keep the old hpred (same as above)
    rrps <- left_join(rrps %>% rename(hpred_old = hpred),
                      .tab_scenario %>%
                        select(id_original, po_obstruction_height) %>%
                        rename(hpred_new= po_obstruction_height),
                      by = join_by(id_original)
    )  %>%
      mutate(
        hpred = case_when(is.na(hpred_new) ~ hpred_old,
                          .default = hpred_new))
    # In this view we have several ob_id, and repeated values of id_original
    # so the replacement from the .tab_scenario will be made for all the ob_id
    # even if in the end cumulated_dam_impact2 just selects the latest year.
    dam_rioss@dbeel_view_pass <- left_join(dam_rioss@dbeel_view_pass,
                                           .tab_scenario %>%
                                             select(id_original, po_presence_pass) %>%
                                             rename(po_presence_pass_new = po_presence_pass),
                                           by = join_by(id_original)
    ) %>%
      mutate(
        po_presence_pass_old = po_presence_pass,
        po_presence_pass = case_when(is.na(po_presence_pass_new) ~po_presence_pass_old,
                                     .default = po_presence_pass_new)
      )
  }
  ll <- mapply(cumulated_dam_impact2,
               year = .year,
               MoreArgs = list(
                 object = dam_rioss,
                 predicted_height = rrps,
                 pass = dam_rioss@dbeel_view_pass,
                 sps = .species,
                 var = .var
               )
  )
  
  dam_rioss@data <-
    bind_rows(lapply(ll, function(X) X@data))
  dataset <- fn_dataset_model_format(
    rna. = rna,
    basin. = NULL,
    dam_rios. = dam_rioss,
    year. = .year,
    species. = .species,
    var. = .var
  )
  
  return(list(dataset = dataset, dam_rioss = dam_rioss, rrps = rrps))
}

#' this function will build the dataset to be used in m_mapview_dam
#' @param dam_rios_shp. A dam rios object with the shpdam slot filled.
#' @param dam_rios_sub. The subset on the basin
create_dam_layer <- function(dam_rios_sub.,  dam_rios_shp., params., size = FALSE) {

  layer <- dam_rios_shp.@shpdam |>
    st_transform(crs = 4326) |>
    select(-idsegment) |>
    inner_join(filter(dam_rios_sub.@datadam,is_latest_period), by = join_by(op_id)) |>
    # note : dam_rios has been filtered on data in test_shiny_server.qmd but not for datadam.
    # here I only select the latest version, that might need to be changed if we want to
    # display the history of the dam.
    left_join(
      dam_rios_sub.@dbeel_view_pass |> 
        filter(species == convert_code_to_species(params.$species)) |> 
        select(-all_of(c("id_original", "op_id"))),
      by = join_by(ob_id)
    ) 
  layer$id <- seq_len(nrow(layer))
  if (size){
    layer <- layer |>
      select(
        id,
        # op_id,
        id_original,
        op_placename,
        po_obstruction_height,
        hpred,
        po_presence_pass,
        googlemapscoods,
        source_h_chute,
        size)
  }  else {
    layer <- layer |>
      select(
        id,
        # op_id,
        id_original,
        op_placename,
        po_obstruction_height,
        hpred,
        po_presence_pass,
        googlemapscoods,
        source_h_chute
      )
  }
}



# this function is used below twice in observeEvent selectize espece and selectize sector
# updates resfinal, dam_layer, and dam_data and return them
create_layer_data <- function(.result_per_dam, .dam_rios_shp, .params, resinit, resfinal, dam_layer, dam_data){
  resfinal <- resinit
  # this function can be computed with datasets having or not having (init) the size attribute joined
  if (!"size" %in% colnames(resinit$dam_rioss@datadam)){
    resfinal$dam_rioss@datadam <-  left_join(resinit$dam_rioss@datadam,
                                             .result_per_dam |> select(ob_id,rank_dist,perc_flow,rank, delta),
                                             join_by(ob_id)) |> rename(size = delta)
  }
  # see in create_dam_layer, currently only selected is_latest_period in damrioss@datadam
  dam_layer <- create_dam_layer(
    dam_rios_sub. = resfinal$dam_rioss,
    dam_rios_shp. = .dam_rios_shp,
    params.= .params,
    size = TRUE)
  
  dam_data <- dam_layer |>
    sf::st_drop_geometry() |>
    select( -hpred, -googlemapscoods, -source_h_chute)
  
  return(list("dam_layer" = dam_layer, "dam_data" = dam_data, "resfinal" = resfinal))
}

# This function is for the shiny server_mont0.R it calculates the scenario with no dams
# it starts with dam_rios which should have been loaded when first launching the program
# It loads the model selected in param but not the bayesian model which is too big and loaded at startup.
# then makes the selection and calculation of cumulated dam impact on a subbasin.
# It will create a dummy table, based on the data selected which only contain the dams of 
# the sub basins and sets them to zero.
# New predictions are performed both for the current state (resinit) and for the 
# dummy data with dams set to zero resallzero.
calculate_scenario_zero <- function(dam_rios, newpred,  params, status){
  model_gamma_string <- switch(params$species,
                               "sat" = "msat_lb_glm_gammafinal.Rdata",
                               "eel" = "TODO",
                               "ala" = NULL,
                               "lpm" = NULL
  )
  load(file.path(ddatawd, model_gamma_string))
  model_gamma <- get(gsub(".Rdata", "", model_gamma_string))
  rm("model_gamma_string")
  model_delta_string <- switch(params$species,
                               "sat" = "msat_lb_glm_deltafinal.Rdata",
                               "ala" = "mala_lb_glm_deltafinal.Rdata",
                               "eel" = "mang_lb_glm_deltafinal.RData",
                               "lpm" = "mlpm_lb_glm_deltafinal.Rdata"
  )
  load(file.path(ddatawd, model_delta_string))
  model_delta <- get(gsub(".Rdata", "", model_delta_string))
  rm("model_delta_string")
  # model habitat is loaded in global.R
  resinit <- fn_dataset_model_basin_scenario(
    .con = status$con,
    .sub_basin = params$sous_bassin,
    .tab_scenario = NULL,
    .var = params$var,
    .dam_rios = dam_rios,
    .rrp = rrp
  )
  # running with all dams set to zero
  # this will get rid of duplicated values over time
  # dummy_table currnenty puts height to zero and does not touch the pass
  dummy_table <- resinit$dam_rioss@datadam |>
    select(id_original, ob_id, po_obstruction_height) |>
    left_join(resinit$dam_rioss@dbeel_view_pass |> 
                filter(species==params$species) |>
                select(ob_id, po_presence_pass), by = join_by(ob_id))
  dummy_table$po_obstruction_height <- 0
  stopifnot(sum(duplicated(dummy_table$id_original))==0)
  resallzero <- fn_dataset_model_basin_scenario(
    .con = status$con,
    .sub_basin = params$sous_bassin,
    .tab_scenario = dummy_table,
    .var = params$var
  )
  
  stopifnot(sum(resallzero$dataset$cs_height_10_pco30-resinit$dataset$cs_height_10_pco30)!=0)
  
  newpredallzero <- predict_dam_effect(
    .dataset = resallzero$dataset,
    .year = params$year,
    .species = params$species,
    .model_delta = model_delta,
    .model_gamma = model_gamma,
    .model_habitat = model_habitat
  )
  newpredinit <- predict_dam_effect(
    .dataset = resinit$dataset,
    .year = params$year,
    .species = params$species,
    .model_delta = model_delta,
    .model_gamma = model_gamma,
    .model_habitat = model_habitat
  )
  # some predictions go awry.
  plafond <- function(x, digits){ceiling(x*10^digits)/10^digits}
  max_density <- newpredallzero %>%
    pull(density) %>% max() %>% plafond(2)
  newpredallzero$gain <- newpredallzero$density - newpredinit$density
  newpredallzero$delta <- newpredallzero$pred_n - newpredinit$pred_n
  newpred$newpredallzero <- newpredallzero
  newpred$newpredinit <- newpredinit
  newpred <- newpred
  return(list("resinit" = resinit, "newpred" = newpred))
}




# this function is used below twice in observeEvent selectize espece and selectize sector
# updates the reactiveValues resinit, dam_layer, and dam_data 
# I'm passing the reactiveValues as argument to the function to trigger their update when the function is called
# (copilot) In a Shiny app, when you're working with a reactiveValues() object inside a function, you do not need to return it to the .GlobalEnv. 
# Instead, you should pass it as an argument to the function if you want to modify or access it.

create_layer_data <- function(.result_per_dam, .dam_rios_shp, .params, resinit, resfinal, dam_layer, dam_data){
  resfinal <- resinit
  # this function can be computed with datasets having or not having (init) the size attribute joined
  if (!"size" %in% colnames(resinit$dam_rioss@datadam)){
    resfinal$dam_rioss@datadam <-  left_join(resinit$dam_rioss@datadam,
                                             .result_per_dam |> select(ob_id,rank_dist,perc_flow,rank, delta),
                                             join_by(ob_id)) |> rename(size = delta)
  }
  # see in create_dam_layer, currently only selected is_latest_period in damrioss@datadam
  dam_layer <- create_dam_layer(
    dam_rios_sub. = resfinal$dam_rioss,
    dam_rios_shp. = .dam_rios_shp,
    params.= .params,
    size = TRUE)
  
  dam_data <- dam_layer |>
    sf::st_drop_geometry() |>
    select( -hpred, -googlemapscoods, -source_h_chute)
  
  return(list("dam_layer" = dam_layer, "dam_data" = dam_data, "resfinal" = resfinal))
}

# this funcitonis called from server_mont0 it calcules the effect of "no dams"
# it actually returns a list, don't put any confidence in the behaviour of reactiveVal()
# first run the function to update the value, return them, and then run output$whatever
calculate_scenario_zero <- function(resinit, newpred,  params, status){
  model_gamma_string <- switch(params$species,
                               "sat" = "msat_lb_glm_gammafinal.Rdata",
                               "eel" = "TODO",
                               "ala" = NULL,
                               "lpm" = NULL
  )
  load(file.path(ddatawd, model_gamma_string))
  model_gamma <- get(gsub(".Rdata", "", model_gamma_string))
  rm("model_gamma_string")
  model_delta_string <- switch(params$species,
                               "sat" = "msat_lb_glm_deltafinal.Rdata",
                               "ala" = "mala_lb_glm_deltafinal.Rdata",
                               "eel" = "mang_lb_glm_deltafinal.RData",
                               "lpm" = "mlpm_lb_glm_deltafinal.Rdata"
  )
  load(file.path(ddatawd, model_delta_string))
  model_delta <- get(gsub(".Rdata", "", model_delta_string))
  rm("model_delta_string")
  # model habitat is loaded in global.R
  resinit <- fn_dataset_model_basin_scenario(
    .con = status$con,
    .sub_basin = params$sous_bassin,
    .tab_scenario = NULL,
    .var = params$var,
    .dam_rios = resinit$dam_rioss,
    .rrp = rrp
  )
  # running with all dams set to zero
  # this will get rid of duplicated values over time
  # dummy_table currnenty puts height to zero and does not touch the pass
  dummy_table <- resinit$dam_rioss@datadam |>
    select(id_original, ob_id, po_obstruction_height) |>
    left_join(resinit$dam_rioss@dbeel_view_pass |> 
                filter(species==params$species) |>
                select(ob_id, po_presence_pass), by = join_by(ob_id))
  dummy_table$po_obstruction_height <- 0
  stopifnot(sum(duplicated(dummy_table$id_original))==0)
  resallzero <- fn_dataset_model_basin_scenario(
    .con = status$con,
    .sub_basin = params$sous_bassin,
    .tab_scenario = dummy_table,
    .var = params$var
  )
  
  stopifnot(sum(resallzero$dataset$cs_height_10_pco30-resinit$dataset$cs_height_10_pco30)!=0)
  
  newpredallzero <- predict_dam_effect(
    .dataset = resallzero$dataset,
    .year = params$year,
    .species = params$species,
    .model_delta = model_delta,
    .model_gamma = model_gamma,
    .model_habitat = model_habitat
  )
  newpredinit <- predict_dam_effect(
    .dataset = resinit$dataset,
    .year = params$year,
    .species = params$species,
    .model_delta = model_delta,
    .model_gamma = model_gamma,
    .model_habitat = model_habitat
  )
  newpred$newpredallzero <- newpredallzero
  newpred$newpredinit <- newpredinit
  newpred <- newpred
  return(list("resinit" = resinit, "newpred" = newpred))
}


calculate_values_for_box <- function(newpred, dam_layer){
  newpredallzero <- newpred$newpredallzero 
  newpredinit <- newpred$newpredinit 
  plafond <- function(x, digits){ceiling(x*10^digits)/10^digits}
  max_density <- round(newpredallzero %>%
    pull(density) %>% max() %>% plafond(2),2)
  newpredallzero$gain <- newpredallzero$density - newpredinit$density
  newpredallzero$delta <- newpredallzero$pred_n - newpredinit$pred_n
  pourcent_juv <- 100*round((sum(newpredallzero$pred_n) - sum(newpredinit$pred_n))/sum(newpredallzero$pred_n), 2)
  dam_layer$po_presence_pass[is.na(dam_layer$po_presence_pass)] <- FALSE
  pourcent_pass <- 100 *round(sum(dam_layer$po_presence_pass)/nrow(dam_layer),2)
  vals <- list()
  vals$mean_density <-  round(mean(newpredinit$density),2)
  vals$mean_density_pristine <- round(mean(newpredallzero$density),2)
  vals$max_density <- max_density
  vals$mean_gain_density <- round(mean(newpredallzero$gain), 2)
  vals$Njuv_actuel <- round(sum(newpredinit$pred_n))
  vals$Njuv_pristine <- round(sum(newpredallzero$pred_n))
  vals$pourcent_juv <- sprintf("%s%%", pourcent_juv )
  vals$pourcent_passe <- sprintf("%s%%", pourcent_pass)
  vals$nb_dam <- nrow(dam_layer)
  vals$nb_pass <- sum(dam_layer$po_presence_pass)
  return(vals)
}

