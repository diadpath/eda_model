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
    "[K1]", "LOIRE", "basin",
    "[K28]", "DORE", "name", 
    "[K29]", "DORE", "name",
    "[K2]", "ALLIER", "basin",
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

# function to create the dataset
fn_dataset_model <- function(
    .species = "saumon",
    .path = ddatawd,
    .con = con,
    .annee = 2022,
    .reload = FALSE) {
  # Generate data
  if (!file.exists(file.path(.path, "rna.Rdata")) ||
    !file.exists(file.path(.path, "rnhydro.Rdata")) ||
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
    load(file.path(.path, "rnhydro.Rdata"))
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

  if (!file.exists(file.path(ddatawd, str_c(
    params$species,
    "_", "dam_rios_p_sp.Rdata"
  ))) | .reload) {
    if (!exists("dam_rios")) {
      stop("object dam_rios missing, have you run loaddata ?")
    }
    if (!exists("rrp")) {
      stop("object rrp missing, have you run loaddata ")
    }
    ll <- mapply(cumulated_dam_impact2,
      year = years,
      MoreArgs = list(
        object = dam_rios,
        predicted_height = rrp,
        pass = dam_rios@dbeel_view_pass,
        sps = params$species,
        var = params$var
      )
    )
    # currently we run with only one year,
    # but the script is able to handle several
    # years see dam_montepomi.Rmd in edamodel/eda2.3/report/montepomi
    dam_rios_p <- dam_rios
    df_interval <-
      data.frame(
        year = params$year, interval =
          cut(2022, params$year, include.lowest = TRUE)
      )
    dam_rios_p@data <-
      bind_rows(lapply(ll, function(X) X@data))
    dam_rios_p@data <-
      left_join(dam_rios_p@data, df_interval, by = c("year" = "year"))
    stopifnot("year" %in% colnames(dam_rios_p@data))
    dam_rios_p_sp <- dam_rios_p
    save(dam_rios_p_sp,
      file = file.path(
        ddatawd,
        str_c(params$species, "_", "dam_rios_p_sp.Rdata")
      )
    )
  } else {
    # chargement des données de cumul d'ouvrage chargées précedemment
    load(file = file.path(.path, str_c(.species, "_dam_rios_p_sp.Rdata")))
  }
  dataset <- rna %>%
    left_join(basin, by = "seaidsegment") %>%
    dplyr::select(-"seaidsegment") %>%
    left_join(
      dam_rios_p_sp@data %>%
        dplyr::select(idsegment, starts_with("cs_height")),
      by = c("idsegment" = "idsegment")
    ) %>%
    mutate(annee = .annee) %>%
    fun_bv()
  # we need a spatial query so we need the geom
  dataset <- dataset %>% mutate_if(is.character, as.factor)
  dataset$cl_annee <- as.factor(dataset$annee)
  dataset$cl_emu <- as.factor(dataset$emu)
  dataset$cl_idbverr <- as.factor(dataset$idbverr)
  dataset$cl_geol_type <- as.factor(dataset$geol_type)
  if (.species == "anguille") {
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
  dataset$lmedianflowm3ps <- log(dataset$medianflowm3ps)
  dataset$l_slope <- log(dataset$slope + 1)
  dataset$sqrtslope <- sqrt(dataset$slope) # TODO CHANGE MODEL
  dataset$lQ <- dataset$lmedianflowm3ps
  cat(sprintf("dataset has %s lines \n", nrow(dataset)))
  dataset$lriverwidth[dataset$riverwidth == 0] <-
    log(dataset$riverwidth + 0.001)[dataset$riverwidth == 0]
  dataset$lmedianflowm3ps[dataset$medianflowm3ps == 0] <-
    log(dataset$medianflowm3ps[dataset$medianflowm3ps == 0] + 0.001)
  inf <- dataset %>% purrr::map_dbl(.f = ~ sum(is.infinite(.)))
  if (sum(inf) > 0) {
    cat("Column with infinite\n")
    print(inf[inf > 0])
  }
  return(dataset)
}

# .dataset <- dataset
# .path <- ddatawd
# .sub_basin <- NULL
# .year <- params$year
# .species <- params$species
# .model_delta <- "msat_lb_glm_deltafinal.Rdata"
# .model_gamma <- "msat_lb_glm_gammafinal.Rdata"
# .model_habitat <- "model_beta_bayesmprior3slope3.rds"
predict_dam_effect <- function(
    .dataset,
    .path = ddatawd,
    .sub_basin = NULL,
    .year = params$year,
    .species = params$species,
    .model_delta,
    .model_gamma = NULL,
    .model_habitat = NULL,
    .tablenewdata = NULL,
    .scenario = params$scenario) {
  if (!is.null(.tablenewdata)) {
    # TODO Develop when .tablenewdata comes from the shiny
    # do something to integrate the small change in the vectors
    # of height and pass corresponding to the whole dataset
    # dam_rios<- rerun_model_with_new_dams(updated_predicted_height,
    # updated_pass)  replace column cs_height_something with new data
  }

  # model_delta --------------------
  .dataset$pred_delta <- predict(.model_delta,
   type = "response",
   newdata = .dataset)
  # model_gamma --------------------
  .dataset$pred_gamma <- predict(.model_gamma, 
  type = "response",
   newdata = .dataset)
  # model habitat ------------------
  .dataset <- .dataset[.dataset$region != "COTIERS VENDEENS", ]
  newserr <- .dataset %>%
    select(
      idsegment, presencesaumon, lQ, sqrtslope, region,
      idbvhydro, wettedsurfacem2
    ) %>%
    mutate(
      region = toupper(region),
      idbvhydro = as.character(idbvhydro)
    ) %>%
    st_drop_geometry()
  newserr1 <- newserr %>% filter(presencesaumon == 1)
  newserr2 <- newserr %>% filter(presencesaumon == 1 | presencesaumon == 2)

  tidy_epred1 <- model_habitat %>%
    epred_draws(
      newdata = newserr1,
      allow_new_levels = TRUE
    )
  tidy_epred2 <- model_habitat %>%
    epred_draws(
      newdata = newserr2,
      allow_new_levels = TRUE
    )


  tidy_epred_sum <-
    bind_rows(
      tidy_epred1 %>%
        mutate(
          surfacerr = .epred * wettedsurfacem2,
          type = "actuel"
        ) %>%
        ungroup() %>%
        group_by(.draw, region, idbvhydro, type) %>%
        summarize(surf = sum(surfacerr)),
      tidy_epred2 %>%
        mutate(
          surfacerr = .epred * wettedsurfacem2,
          type = "historique"
        ) %>%
        ungroup() %>%
        group_by(.draw, region, idbvhydro, type) %>%
        summarize(surf = sum(surfacerr))
    )

  tidy_epred_idsegment_median <- bind_rows(
    tidy_epred1 %>%
      mutate(
        surfacerr = .epred * wettedsurfacem2,
        type = "actuel"
      ) %>%
      ungroup() %>%
      group_by(idsegment, type) %>%
      summarize(surf = median(surfacerr)),
    tidy_epred2 %>%
      mutate(
        surfacerr = .epred * wettedsurfacem2,
        type = "historique"
      ) %>%
      ungroup() %>%
      group_by(idsegment, type) %>%
      summarize(surf = median(surfacerr))
  )

  if (.scenario == "actuel") {
    tidy_epred_idsegment <- tidy_epred1
  } else {
    tidy_epred_idsegment <- tidy_epred2
  }

  tidy_epred_idsegment2 <- .dataset %>%
    select("idsegment", "cl_idbverr", "pred_delta", "pred_gamma", "temperature", "l_slope") %>%
    left_join(tidy_epred_idsegment, by = "idsegment") %>%
    #mutate(pred_gamma = pmin(pred_gamma, 200)) %>%
    mutate(n = pred_delta * pred_gamma * .epred * wettedsurfacem2 / 100 %>%
    group_by( )

  # the_big <- tidy_epred_idsegment2 %>%
  #   group_by(idsegment, cl_idbverr) %>%
  #   summarize(
  #     median_n = median(n),
  #     temperature = median(temperature),
  #     l_slope = median(l_slope)
  #   ) %>%
  #   arrange(desc(median_n)) %>%
  #   head(100) %>%
  #   select(idsegment, cl_idbverr, temperature, l_slope, median_n)

    #View(the_big)

  tidy_epred_idsegment2 %>%
    ggplot(aes(x = n, y = idsegment)) +
    stat_halfeye(side = "both", normalize = "xy")
  mutate(idbvhydro = factor(idbvhydro, levels = ranked_median$idbvhydro)) %>%
    ggplot(aes(x = surf, y = idbvhydro, fill = type)) +
    stat_halfeye(side = "both", normalize = "xy") +
    labs(x = "sum(surface err)", y = "Density", fill = "type") +
    facet_wrap(~region, scales = "free_y") +
    theme(legend.position = "bottom")

  (ranked_median <- tidy_epred_sum %>%
    dplyr::filter(type == "historique") %>%
    group_by(idbvhydro) %>%
    summarize(mediansurf = median(surf)) %>%
    arrange(mediansurf))

  tidy_epred_sum %>%
    mutate(idbvhydro = factor(idbvhydro, levels = ranked_median$idbvhydro)) %>%
    ggplot(aes(x = surf, y = idbvhydro, fill = type)) +
    stat_halfeye(side = "both", normalize = "xy") +
    labs(x = "sum(surface err)", y = "Density", fill = "type") +
    facet_wrap(~region, scales = "free_y") +
    theme(legend.position = "bottom")
}
