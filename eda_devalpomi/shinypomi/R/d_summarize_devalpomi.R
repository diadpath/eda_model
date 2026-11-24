# espece. <-"eel"; basin.<-"Loire";repartion. <-"current"; migration. <- "Vilaine"
# ldeval <- shiny_deval_list[[espece.]][[basin.]][[repartition.]][[migration.]][[model_missing.]]
# summarize_devalpomi(ldeval, species="eel")
#' @param idsegment NULL for the whole Loire-Bretagne area, otherwise the segments
#' of the selected basin (d_basin_segments(), #96). The production and mortality
#' are those of the fish produced on these segments (mortality on their whole
#' path to the sea, including the dams downstream outside the basin), the dams
#' are those located on these segments. The tablemortalitydam must contain the
#' idsegment of the dam (added by d_filter_select_input()).
summarize_devalpomi <- function(ldeval, species, idsegment = NULL){
  if (!is.null(idsegment)) {
    if (!"idsegment" %in% names(ldeval$tablemortalitydam)) {
      stop("tablemortalitydam must contain idsegment, use d_filter_select_input()")
    }
    ldeval$data <- ldeval$data[ldeval$data$idsegment %in% idsegment, ]
    ldeval$tablemortalitydam <- ldeval$tablemortalitydam[ldeval$tablemortalitydam$idsegment %in% idsegment, ]
  }
  cat(
      str_c(
          "Average turbine mortality per segment on migration pathways \n",
          "for the basin portion located upstream from the first HPP dam = ",
          round(mean(ldeval$data$"mort_rate", na.rm = TRUE), 2),
          "\n"
      )
  )
  
  mort_rate_all <- ldeval$data$"mort_rate"
  # by putting zero to NA we reduce average mortalty
  mort_rate_all[is.na(mort_rate_all)] <- 0
  cat(
      str_c(
          "Mean mortality per riversegment on migration pathways \n",
          "for the whole basin = ",
          round(mean(mort_rate_all, na.rm = TRUE), 2),
          "\n"
      )
  )
  
  nb_mort <- sum(ldeval$data$nb_mort, na.rm = TRUE)
  cat(
      str_c(
          "Number of fish predicted as killed per year in the turbines in the basin  N = ",
          round(nb_mort),
          "\n"
      )
  )
  
  cat(str_c(
          "Average mortality rate when crossing hydro-power plants =",
          round(mean(
                  ldeval$tablemortalitydam$mort_rate, na.rm = TRUE
              ), 2),
          "\n"
      ))
  
  cat(
      str_c(
          "Average mortality rate (within turbines only) for fish passing in the turbines =",              
          ifelse(species == "eel",
              round(mean(ldeval$tablemortalitydam$mortality_eel, na.rm = TRUE), 2),
              round(mean(ldeval$tablemortalitydam$mortality_smolt, na.rm = TRUE), 2)                  
          ),
          "\n"
      )
  )
  
  cat(
      str_c(
          "Average mortality rate (within turbines only and non zero values) for fish passing in the turbines =",
          ifelse(species == "eel",
              round(mean(ldeval$tablemortalitydam$mortality_eel[ldeval$tablemortalitydam$mortality_eel > 0 &
                              !is.na(ldeval$tablemortalitydam$mortality_eel)], na.rm = TRUE), 2),
              round(mean(ldeval$tablemortalitydam$mortality_smolt[ldeval$tablemortalitydam$mortality_smolt > 0 &
                              !is.na(ldeval$tablemortalitydam$mortality_smolt)], na.rm = TRUE), 2)
          ),
          "\n")
  
  )
  
if (species == "eel") {
  nsilver <- sum(ldeval$data$nsilver, na.rm = TRUE)
  cat(str_c(
          "Total eel production in the basin = ",
          round(nsilver),
          " ",
          "\n"
      ))
  cat(str_c(
          "Percentage of eel turbine mortality in the basin = ",
          100 * round(nb_mort / nsilver, 3),
          "%",
          "\n"
      ))
  nb_downstream_bassin <-
      sum(ldeval$data$nsilver[is.na(ldeval$data$"mort_rate")], na.rm = TRUE)
  
  cat(str_c(
          "Number of eel produced downstream from the first HPP dam = ",
          round(nb_downstream_bassin),
          "\n"
      ))
  cat(
      str_c(
          "Percentage of silver eel producted downtream of the first HPP dam ",
          round(100 * nb_downstream_bassin / nsilver, 0),
          "%",
          "\n"
      )
  )
  cat("-----------------------------------------------------------\n")
} else {
  prod_mod_actu <- sum(ldeval$data$prod_mod_actu, na.rm = TRUE)
  cat(str_c(
          "Total salmon production in the basin = ",
          round(prod_mod_actu),
          " ",
          "\n"
      ))
  cat(str_c(
          "Percentage of salmon turbine mortality in the basin = ",
          100 * round(nb_mort / prod_mod_actu, 3),
          "%",
          "\n"
      ))
  nb_downstream_bassin <-
      sum(ldeval$data$prod_mod_actu[is.na(ldeval$data$"mort_rate")], na.rm = TRUE)
  
  cat(str_c(
          "Number of salmon produced downstream from the first HPP dam = ",
          round(nb_downstream_bassin),
          "\n"
      ))
  cat(
      str_c(
          "Percentage of salmon producted downtream of the first HPP dam ",
          round(100 * nb_downstream_bassin / prod_mod_actu, 0),
          "%",
          "\n"
      )
  )
  cat("-----------------------------------------------------------\n")
}


list_sauv <- list(
    "mean_tau_zetta_up" = round(mean(ldeval$data$"mort_rate", na.rm = TRUE), 3),
    "mean_tau_zetta" = round(mean(mort_rate_all, na.rm = TRUE), 3),
    "Ndagger(sumnbmort)" = round(sum(nb_mort, na.rm = TRUE)),
    "Ndagger" = round(sum(
            ldeval$tablemortalitydam$net_nb_killed, na.rm = TRUE
        )),
    "Nddagger" = round(
        sum(ldeval$tablemortalitydam$potential_nb_killed, na.rm = TRUE)
    ),
    "mean_tau" = round(mean(
            ldeval$tablemortalitydam$"mort_rate", na.rm = TRUE
        ), 3),
    # number of hydropower dams used in mean_tau (#96)
    "n_dam" = sum(!is.na(ldeval$tablemortalitydam$"mort_rate")),
    "N" = ifelse(species == "eel", 
        round(sum(ldeval$data$nsilver, na.rm = TRUE)),
        round(sum(ldeval$data$prod_mod_actu, na.rm = TRUE))),
    "T_dagger" = 100 * round(
        sum(nb_mort, na.rm = TRUE) /
            ifelse(species == "eel",
                sum(ldeval$data$nsilver, na.rm = TRUE),
                sum(ldeval$data$prod_mod_actu, na.rm = TRUE)),
        3
    ),
    # number of fish produced downstream from all the hydropower dams (#96)
    "Ndown_n" = nb_downstream_bassin,
    "Ndown" = round(100 * nb_downstream_bassin /
            ifelse(species == "eel",
                nsilver,
                prod_mod_actu), 0))
return(list_sauv)
}
