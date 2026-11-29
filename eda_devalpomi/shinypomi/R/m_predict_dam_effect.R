#' Fonction de prédiction de l'effet des ouvrages 
#' 
#' Prédiction de l'effet des ouvrage en combinant les modèles delta
#'   (`.model_delta`), gamma (`.model_gamma`) et les predictions de surface
#' d'habitat (`.model_habitat`) . Si `.predict_habitat` est FALSE, alors 
#' il faut passer un dataset the predictions existante dans `.initial_pred`
#' et contenant la prédiction de l'effet de l'habitat, colonnes `idsegment,
#' cl_idbverr, pred_delta, pred_gamma, wettedsurfacem2`. 
#'  La prédiction est effectuée sur dataset, un objet créé par
#' `fn_dataset_model` (lancement sur tout) ou  `fn_dataset_model_basin_scenario`.
#' @param .dataset Un jeu de données pour effectuer les predictions préparé par
#' `fn_dataset_model_basin_scenario` ou `fn_dataset_model`.
#' @param .path  Le chemin vers les données `.path <- ddatawd`
#' @param .year L'année en cours par défaut 2022 les markdown et le shiny `params$year`
#' @param .species L'espèce en cours défaut "sat" le plus souvent params$species
#' @param .model_delta Le modèle delta pour l'espèce en cours
#' @param .model_gamma Le modèle gamma pour l'espèce en cours
#' @param .model_habitat Le modèle habitat pour l'espèce en cours 
#' @param .scenario Default NULL, Un tableau avec les colonnes params$scenario
#' @param .predict_habitat Default FALSE faut il reprédire les habitats, note si c'est
#' FALSE on ne peut plus calculer  sd_n, q25n, q75n car je n'ai plus les tirages de l'habitat
#' seulement les résultats. If FALSE il faut fournir .initial_pred
#' @param .habitat_source Le type d'habitat (utilisée pour Saumon et Lamproies), defaut "all", "1" courant, "2" pristine.
#' @param .verbose Default TRUE.
#' @param .initial_pred Default NULL. Si .predict_habitat est FALSE il faut passer 
#' un jeu de données avec des prédictions d'habita e.g. predlist$pred$predallzero
#' @param draws Le nombre de tirages passés à epred_draws lorsque .predict_habitat n'est pas nul.
#' @return Un jeu de données avec les prédictions par idsegment et contenant les colonnes
#'  pred_delta, pred_gamma, pred_habitat, pred_n, (sd_n, q25_n, q75_n).

m_predict_dam_effect <- function(
    .dataset,
    .path = ddatawd,
    .year = 2022,
    .species = c("sat","ala","lpm", "eel"),
    .model_delta = NULL,
    .model_gamma = NULL,
    .model_habitat = NULL,
    .scenario = NULL,
    .predict_habitat = FALSE,
    .habitat_source = c("all","1","2"),
    .initial_pred = NULL,
    .verbose = TRUE,
    .ndraws = NULL
) {
  .habitat_source <- match.arg(.habitat_source)
  .species <- match.arg(.species)
  if (!(.species %in% c("sat","lpm")) & .habitat_source != "all") warning("You are using habitat types 1 or 2 for ala or ang and this will be ignored")
  # model_delta --------------------
  if (.verbose) cat("Model delta \n")
  .dataset$pred_delta <- predict(.model_delta,
                                 type = "response",
                                 newdata = .dataset
  )
  # model_gamma --------------------
  if (.species %in% c("sat", "eel")) {
    if (.verbose) cat("Model gamma \n")
    existing_basins <- .model_gamma$xlevels$cl_idbverr
    new_basins <- unique(as.character(.dataset$cl_idbverr))
    which_missing <- !new_basins %in% existing_basins
    new_basins_missing <- c(new_basins[which_missing], "LOIRE")
    if (.verbose) cat(sprintf("New bassins set to 'COUESNON' : %s \n", paste(new_basins_missing, collapse = ",")))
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
  }
  # model habitat ------------------
  if (.species %in% c("sat", "lpm")) {
    if (.predict_habitat) {
      if (.verbose) cat("Running predictions (.habitat_pred = TRUE) for habitat with epred_draws, this might take a while (> 1 min...) \n")
      .dataset <- .dataset[.dataset$region != "COTIERS VENDEENS", ]
      .dataset_habitat <- .dataset |>
        select(
          idsegment,
          lQ,
          sqrtslope,
          cl_idbverr,
          wettedsurfacem2,
          region
        )  |>       mutate(
          region = toupper(as.character(region)),
          region = as.factor(region) 
        ) 
      # these predictions correspond to sqrt(ratio)
      tidy_epred_idsegment <- .model_habitat |>
        epred_draws(
          newdata = .dataset_habitat,
          ndraws = .ndraws
        )
      
#        this operation take 77 s for Loire Bretagne (without ungroup below it takes 122)
      
      predictions_final <- .dataset |>
        # presence_saumon is passed by tidy_epred_idsegment
        select(any_of(c("idsegment",  "pred_delta", "pred_gamma", "lengthriverm", "riverwidthm", "presencesaumon"))) |>
        inner_join(tidy_epred_idsegment |> ungroup() |> select(c("idsegment" , "region", "cl_idbverr", ".epred")),
                    by = join_by(idsegment)) |>
        mutate(
          pred_ratio = .epred^2,
          pred_habitat = pred_ratio * lengthriverm * riverwidthm, 
          n = pred_delta * pred_gamma * pred_habitat / 100
        ) |>
        summarize(
          pred_delta = first(pred_delta),
          pred_gamma = first(pred_gamma),
          pred_habitat = median(pred_habitat),
          pred_n = median(n),
          sd_n = sd(n),
          q25_n = quantile(n, 0.25, na.rm = TRUE),
          q75_n = quantile(n, 0.75, na.rm = TRUE),
          .by = c(region, idsegment, cl_idbverr, presencesaumon) #using .by instead of group_by (see 
          # dplyr_by per_operation grouping with '.by'/by)
        ) |>
        mutate(density = pred_delta * pred_gamma / 100)

      # we are joining the long dataset (4000 values per idsegment) to the river dataset
      if (.habitat_source == "all") {
        if (.verbose) cat("Using all habitats presencesaumon = 0,1,2 THIS IS PROBABLY WRONG ! \n")
      } else if (.habitat_source == "1") {
        if (.verbose) cat("Restriction predictions to presencesaumon = 1 \n")
        # we only predict where 1 (actual salmon habitat)
        predictions_final[predictions_final$presencesaumon != 1, "pred_habitat"] <- 0
        predictions_final[predictions_final$presencesaumon != 1, "pred_n"] <- 0
      } else if (.habitat_source == "2") {
        # this is both 1 and 2 (actual + pristine)
      if (.verbose) cat("Restriction predictions to presencesaumon = 1 and 2 \n")
        predictions_final[predictions_final$presencesaumon == 0, "pred_habitat"] <- 0
        predictions_final[predictions_final$presencesaumon == 0, "pred_n"] <- 0
      }
      
    } else {
      # here I need to replace and use pred_delta and pred_gamma which have been stored
      # in .dataset and use the pred_habitat stored in .initial_pred
      if (.verbose) cat(sprintf("To avoid re-running calculation (.habitat_pred = FALSE),getting habitat predictions from .initial_pred \n"))
      # We use an existing prediction
      if (is.null(.initial_pred)) {
        stop("If you want to avoid repredicting the habitat you need to provide a 
    dataset with initial_pred containing idsegment, pred_habitat,pred_n, sd_n,
    q25_n and q75_n")
      }
      # checking the .initial_pred has the right format 
      the_cols <- c("idsegment", "pred_habitat", "pred_n")
      if (!all(the_cols %in% colnames(.initial_pred))) {
        miss <- paste(the_cols[!the_cols %in% colnames(.initial_pred)], collapse = ", ")
        stop(sprintf("Column(s) %s missing in .initial_pred", miss)) 
      }
      # checking that .dataset and .initial_pred correspond the same region
      if (!all(.dataset$idsegment %in% .initial_pred$idsegment)) {
        stop(".initial_pred should have all the idsegments of .dataset, check that .initial_pred covers the same basins as .dataset, failed to
           get habitat predictions from .initial_pred")
      }
      # re-running the calculations using new values of gamma and delta
      # Note in that case I can no longer calculate sd_n, q25n, q75n
      predictions_final <- .dataset |>
        select(idsegment, cl_idbverr, pred_delta, pred_gamma, lengthriverm, riverwidthm) |>
        # mutate(wettedsurfacem2 = lengthriverm*riverwidthm) |>  
        inner_join(.initial_pred |>  
                     select(idsegment, pred_habitat, presencesaumon, region),
                   by = join_by("idsegment")) |>
        mutate(density = pred_delta * pred_gamma / 100,
               pred_n = density * pred_habitat)
      # pred_habitat will already have been calculated in 
      # we don't need to restring according to .habitat_source as it has been done
      # already
    } # end else .predict_habitat
    # END SALMON
  } else if (.species == "ala") {
    # criteria for being a suitable idsegment for shad production
    #Distance max 700 km
    #min medianflow 10 m3/s sur la Loire et 5 m3/s en Bretagne
    # max medianflow 730 m3/s
    predictions_final <- .dataset |>
      select(idsegment, pred_delta, wettedsurfacem2, wettedsurfaceotherm2, distanceseam, medianflowm3ps,emu) |>
      mutate(
        pred_habitat =  wettedsurfacem2 + wettedsurfaceotherm2 ,
        pred_habitat = ifelse(distanceseam < 700000, pred_habitat, 0),
        pred_habitat = ifelse(medianflowm3ps < 730, pred_habitat, 0),
        pred_habitat = ifelse((medianflowm3ps > 5 & emu == 'FR_Bret') |
                                (medianflowm3ps > 10 & emu == 'FR_Loir'), pred_habitat, 0),
        pred_n = pred_delta * pred_habitat,
        density = ifelse(pred_n > 0, pred_delta, 0)
        
      ) 
  } else if (.species == "eel") {

    co <- c(
      "large_river" = 0.55,
      "lake" = 0.18,
      "lagoon" = 1.29,
      "reservoir" = 0.05,
      "river" = 1,
      "temp_lake" = 0
    )/2
    
    mat <-
      .dataset |>
      select(wettedasurface_estuarym2,
             wettedasurface_lagoonm2,
             wettedasurface_lakem2,
             wettedasurface_reservoirm2,
             wettedasurface_riverm2,#fleuve
             wettedasurface_temp_lakem2) |>
      as.matrix() 
    mat[is.na(mat)] <- 0
    mat2 <- matrix(co[c("lagoon","lagoon","lake","reservoir","large_river","temp_lake")], 
                   nrow = 6, ncol = 1)
    
    # Currently the riverSurface is wrong .... change that
    
    .dataset$coeffwettedsurfaceother <- as.vector((mat %*% mat2)/rowSums(mat, na.rm = TRUE))
    .dataset$coeffwettedsurfaceother[is.na(.dataset$coeffwettedsurfaceother)] <- 0
    #plot(log(rowSums(mat)),log(.dataset$wettedsurfaceotherm2)) # a perfect line, nothing's missed
    #hist(.dataset$coeffwettedsurfaceother)
  
    predictions_final <- .dataset |>
      select(idsegment, pred_delta, pred_gamma,wettedsurfacem2, wettedsurfaceotherm2, coeffwettedsurfaceother, emu) |>
      mutate(
        pred_delta = ifelse(pred_delta < 0.01, 0 , pred_delta),
        pred_habitat =  wettedsurfacem2 + wettedsurfaceotherm2 * coeffwettedsurfaceother ,
        density = pred_delta * pred_gamma, # this is density per m2
        pred_n = density * pred_habitat
      ) 
    
  } # end eel
  return(predictions_final)
}