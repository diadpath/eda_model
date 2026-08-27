#' Core function to build the dataset for rn_dataset_model and fn_dataset_model_basin_scenario
#' @description
#' This function can be launched from fn_dataset_model or
#' fn_dataset_model_basin_scenario, where a subselection of basin is made,
#' and a scenario is launched.
#' @param rna. The rna dataset (attributes of the river network)
#' @param basin. The basin used to create a subselection of data, must be null when
#' launched from fn_dataset_model_basin_scenario 
#' @param year. The year to calculate the cumulated value
#' @param species. The species
#' @param var. Defaut NULL, la variable ou les variables d'ouvrages sélectionnées pour effectuer le calcul de cumul d'ouvrages avec la fonction `cumulated_dam_impact2`.
#' @returns A data.frame of rivers with columns ready for prediction.
#' @note : 
#' Basin is null when this function is launched from fn_dataset_model_basin_scenario
#'  As it joins dam_rios.@data which is already diminished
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
  
  if (species. == 'ala') {
    dataset$idbverr[(dataset$emu %in% "FR_Loir" & dataset$idbverr != "ALLIER" )| is.na(dataset$idbverr)] <- "Loire"
    dataset$idbverr[dataset$idbverr == "ALLIER" & !is.na(dataset$idbverr)] <- "Allier"
    dataset$idbverr[dataset$emu %in% "FR_Bret"] <- "Bretagne"
    dataset <- dataset |>
      mutate(across(all_of(c("region", "name")), ~ replace_na(.x, "")))
  }
  
  # we need a spatial query so we need the geom
  # CHECK THIS ! MIGHT BE BREAKING CHANGE FOR SALMON
  #dataset <- dataset %>% mutate_if(is.character, as.factor) 
  dataset$cl_annee <- as.factor(dataset$annee)
  dataset$cl_emu <- as.factor(dataset$emu)
  dataset$cl_idbverr <- as.factor(dataset$idbverr)
  dataset$cl_geol_type <- as.factor(dataset$geol_type)

  
  if (species. == "eel") {
    dataset$cl_ef_fishingmethod <- as.factor("Whole")
    dataset$distanceseakm. <- dataset$distanceseam / 1000
    dataset$distanceseakm.[dataset$distanceseakm. > 500] <- 500
    dataset$ef_wetted_area <- 600
    dataset$idbverr[is.na(dataset$idbverr)] <- "OTHER"
    dataset$cl_idbverr <- as.factor(dataset$idbverr)
    # names related to surface details
    names_surf <- c(colnames(dataset)[grepl("wettedasurface_", colnames(dataset))], "coeffwettedsurfaceother")
    dataset <- dataset |>
      mutate(across(any_of(names_surf), ~ replace_na(.x, 0)))
    dataset <- dataset |>
      mutate(across(all_of(c("region", "name")), ~ replace_na(.x, "")))
      }
  # FIX BUG there is one instance, FR212001 where I have a negative surface ?
  dataset$wettedsurfacem2 = abs(dataset$wettedsurfacem2)  
  nas <- dataset %>% purrr::map_dbl(.f = ~ sum(is.na(.)))
  cat("Column with na\n")
  print(nas[nas > 0])
  cat("those lines will be removed from dataset\n")
 
  rows_to_keep <- complete.cases(dataset)
  dataset <- dataset[rows_to_keep ,]
                   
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
