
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
#  .predict_habitat => faut il reprédire les habitats ?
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
  
  # model habitat ------------------
  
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
      mutate(density = pred_delta * pred_gamma / 100)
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
      select(idsegment, cl_idbverr, pred_delta, pred_gamma, wettedsurfacem2) |>
      inner_join(.initial_pred |> ungroup() |> 
                   select(idsegment, pred_habitat),
                 by = join_by("idsegment")) |>
      mutate(density = pred_delta * pred_gamma,
             pred_n = density * pred_habitat * wettedsurfacem2 / 100)
  }
  return(tidy_epred_idsegment_final)
}