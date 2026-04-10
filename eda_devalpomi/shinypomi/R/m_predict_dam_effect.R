#' Prédiction de l'effet des ouvrages en combinant les modèles delta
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
#' seulement les résultats.
#' @param .verbose Default TRUE.
#' @param .initial_pred Default NULL.
#' @param draws Le nombre de tirages passés à epred_draws lorsque .predict_habitat n'est pas nul.
#' @return Un jeu de données avec les prédictions par idsegment et contenant les colonnes
#'  pred_delta, pred_gamma, pred_habitat, pred_n, (sd_n, q25_n, q75_n).

m_predict_dam_effect <- function(
    .dataset,
    .path = ddatawd,
    .year = 2022,
    .species = "sat",
    .model_delta = NULL,
    .model_gamma = NULL,
    .model_habitat = NULL,
    .scenario = NULL,
    .predict_habitat = FALSE,
    .initial_pred = NULL,
    .verbose = TRUE,
    .ndraws = NULL
) {
  # model_delta --------------------
  if (.verbose) cat("Model delta \n")
  .dataset$pred_delta <- predict(.model_delta,
                                 type = "response",
                                 newdata = .dataset
  )
  # model_gamma --------------------
  if (.species == "sat") {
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
  if (.species %in% c("sat", "lpm")){
    if (.predict_habitat) {
      if (.verbose) ("Running predictions for habitat with epred_draws \n")
      .dataset <- .dataset[.dataset$region != "COTIERS VENDEENS", ]
      .dataset_habitat <- .dataset |>
        select(
          idsegment,
          lQ,
          sqrtslope,
          region,
          cl_idbverr,
          wettedsurfacem2,
          presencesaumon
        ) |>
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
      tidy_epred_idsegment <- .model_habitat |>
        epred_draws(
          newdata = .dataset_habitat,
          ndraws = .ndraws
        )
      #  tidy_epred2 <- .model_habitat %>%
      #    epred_draws(
      #      newdata = newserr2)
      #  if (.scenario == "actuel") {
      #    tidy_epred_idsegment <- tidy_epred1
      #  } else {
      #    tidy_epred_idsegment <- tidy_epred2
      #  }
      tidy_epred_idsegment_final <- .dataset |>
        select(idsegment, cl_idbverr, pred_delta, pred_gamma) |>
        inner_join(tidy_epred_idsegment, by = c("idsegment", "cl_idbverr")) |>
        mutate(
          pred_habitat = .epred,
          n = pred_delta * pred_gamma * pred_habitat * wettedsurfacem2 / 100
        ) |>
        group_by(region, idsegment, cl_idbverr, presencesaumon) |>
        summarize(
          pred_delta = first(pred_delta),
          pred_gamma = first(pred_gamma),
          pred_habitat = median(pred_habitat),
          pred_n = median(n),
          sd_n = sd(n),
          q25_n = quantile(n, 0.25, na.rm = TRUE),
          q75_n = quantile(n, 0.75, na.rm = TRUE)
        ) |>
        mutate(density = pred_delta * pred_gamma /100)
      # we are joining the long dataset (4000 values per idsegment) to the river dataset
    } else {
      if (.verbose) cat(sprintf("Getting habitat predictions from .initial_pred \n"))
      # We use an existing prediction
      if (is.null(.initial_pred)) {
        stop("If you want to avoid repredicting the habitat you need to provide a 
    dataset with initial_pred containing idsegment, pred_habitat,pred_n, sd_n,
    q25_n and q75_n")
      }
      the_cols <- c("idsegment", "pred_habitat", "pred_n")
      if (!all(the_cols %in% colnames(.initial_pred))) {
        miss <- paste(the_cols[!the_cols%in% colnames(.initial_pred)], collapse = ", ")
        stop(sprintf("Column(s) %s missing in .initial_pred", miss)) 
      }
      if (!all(.dataset$idsegment %in% .initial_pred$idsegment)) {
        stop(".initial_pred should have all the idsegments of .dataset, check
           that .initial_pred covers the same basins as .dataset, failed to
           get habitat predictions from .initial_pred")
      }
      # Note in that case I can no longer calculate sd_n, q25n, q75n
      tidy_epred_idsegment_final <- .dataset |>
        select(idsegment, cl_idbverr, pred_delta, pred_gamma, lengthriverm, riverwidthm) |>
        mutate(wettedsurfacem2 = lengthriverm*riverwidthm) |>
        inner_join(.initial_pred |> ungroup() |> 
                     select(idsegment, pred_habitat),
                   by = join_by("idsegment")) |>
        mutate(density = pred_delta * pred_gamma/100,
               pred_n = density * pred_habitat * wettedsurfacem2)
    }
  }
  if (.species == "ala"){
    # criteria for being a suitable idsegment for shad production
    #Distance max 700 km
    #min medianflow 10 m3/s sur la Loire et 5 m3/s en Bretagne
    # max medianflow 730 m3/s
    tidy_epred_idsegment_final <- .dataset |>
      select(idsegment, pred_delta, wettedsurfacem2, wettedsurfaceotherm2, distanceseam, medianflowm3ps,emu) |>
      mutate(
        pred_habitat =  wettedsurfacem2 + wettedsurfaceotherm2 ,
        pred_habitat = ifelse(distanceseam < 700000, pred_habitat, 0),
        pred_habitat = ifelse(medianflowm3ps< 730, pred_habitat, 0),
        pred_habitat = ifelse((medianflowm3ps> 5 & emu == 'FR_Bret') |
                     (medianflowm3ps> 10 & emu == 'FR_Loir'), pred_habitat, 0),
        pred_n = pred_delta * pred_habitat,
        density = ifelse(pred_n>0, pred_delta, 0)

      ) 
  }
  return(tidy_epred_idsegment_final)
}