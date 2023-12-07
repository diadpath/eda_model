#' @title BaseEdaRiosRiversegmentsDbeelSilver class
#' this class has slots similar to BaseEdaRiosRiversegmentsDbeel
#' @note daughter class of BaseEdaRiosRiversegments
#' the joinschema should be processed ahead the class to contain all usefull informations
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @slot data="data.frame" inherited from BaseEda
#' @slot baseODBC="character" inherited from BaseEda
#' @slot table the name of the table to load inherited from BaseEda
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot schema="character" the schema name of the table inherited from BaseEda
#' @slot jointable="character" the table to join with the ccm inherited from BaseEdaCCM
#' @slot joinschema="character" the schema to join with the ccm inherited from BaseEdaCCM
#' @slot traveled_segments the vector of all segments traveled when getting upstream in the rivers inherited from BaseEdaCCM
#' @slot zonegeo="character" the area of the rn selected for the analysis (should contain all sea outlets (wso_id corresponding to the area)
#' @slot datadbeel="data.frame" the data from the dbeel
#' @slot datajoindbeel="data.frame" jointable from eda.
#' @slot sourcedatadbeel="data.frame" content of daughter table in the dbeel which contains station name
#' @slot namesourcedatadbeel="character" name of daughter table in the dbeel which contains station name
#' @slot dataprovider="character" name of the dataprovider
#' @slot viewoperation="character" name of the view loaded
#' @example object=new("BaseEdaRiosRiversegmentsDbeel")

setClass(
  Class = "BaseEdaRiosRiversegmentsDbeelSilver",
  representation = representation(
    zonegeo = "character",
    jointable = "character",
    joinschema = "character",
    datadbeel = "data.frame",
    datadbeelsize = "data.frame",
    datadbeelsilver = "data.frame",
    datajoindbeel = "data.frame",
    sourcedatadbeel = "data.frame",
    prkeystation = "character",
    dataprovider = "character",
    viewoperation = "character",
    viewsize = "character",
    viewsilver = "character"
  ) ,
  prototype = prototype() ,
  contains = "BaseEdaRiosRiversegmentsDbeel"
)

#' Load method for silver eels
#' will also load everything from mother class
#' @returnType Object of class BaseEdaRiosRiversegmentsDbeelSilver
#' @return BaseEdaRiosRiversegmentsDbeelSilver
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object <- dbeel
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod(
  "loaddb",
  signature = signature("BaseEdaRiosRiversegmentsDbeelSilver"),
  definition = function(object,
                        base = c(
                          getOption("eda.dbname"),
                          getOption("eda.host"),
                          getOption("eda.port"),
                          getOption("eda.user"),
                          getOption("eda.password")
                        )) {
    ###########################
    # 0 initialize for glue_sql
    ###########################
    # Load data using the method from BaseEdaRiosRiversegmentsDbeel class
    object <- callNextMethod(object)
    con <- DBI::dbConnect(
      drv = RPostgres::Postgres(),
      host = getOption("eda.host"),
      dbname = getOption("eda.dbname"),
      user = getOption("eda.user"),
      password = getOption("eda.password")
    )
    on.exit(dbDisconnect(con))
    
    # 1/ loading the view silver
    requete <- new("RequeteDBwhere")
    # below how to use sql from a source file
    #con <- file(paste(pgwd,"/EDAcommun/sql/implementation_pose/selectelectrofishing.sql",sep=""))
    #requete@select <- readLines(con) # need a line with nothing at the end of the text
    #close(con)
    requete@select <-
      paste("select * from ", object@viewsilver, sep = "")
    requete <- stacomirtools::query(requete, base)
    object@datadbeelsilver <- requete@query
    cat(paste(
      "data from the",
      object@viewsilver,
      "loaded :",
      nrow(object@datadbeelsilver),
      "lines\n"
    ))
    return(object)
  }
)

# TODO create method to check the silvering data
# TODO MARIA transfer there all the functions to check
## fonctions.R -> Laurent's script
# Functions to determine the silvering stages according to Durif et al (2009) and Pankhurst (1982)
setMethod(
  "silvering_stages",
  signature = signature("BaseEdaRiosRiversegmentsDbeelSilver"),
  definition = function(object) {
    couleur_Durif = c("green", "yellow", "orange", "magenta", "magenta", "blue")
    names(couleur_Durif) = c("I", "FII", "FIII", "FIV", "FV", "MII")
    
    sexe = c("blue", "magenta", "gray")
    names(sexe) = c("male", "femelle", "immature")
    
    pch_sexe = c(16, 22, 23)
    names(pch_sexe) = c("immature", "femelle", "male")
    
    maturite = c("green", "orange", "grey")
    names(maturite) = c("jaune", "pre-migrant", "argentee")
    
    f_stade_Durif = function(donnees) {
      coeffient_Durif = matrix(NA, nrow = 5, ncol = 6)
      colnames(coeffient_Durif) = c("I", "FII", "FIII", "FIV", "FV", "MII")
      rownames(coeffient_Durif) = c("Constant", "BL", "W", "MD", "FL")
      coeffient_Durif[, 1] = c(-61.276, 0.242,-0.108, 5.546, 0.614)
      coeffient_Durif[, 2] = c(-87.995, 0.286,-0.125, 6.627, 0.838)
      coeffient_Durif[, 3] = c(-109.014, 0.280,-0.127, 9.108, 1.182)
      coeffient_Durif[, 4] = c(-113.556, 0.218,-0.103, 12.187, 1.230)
      coeffient_Durif[, 5] = c(-128.204, 0.242,-0.136, 12.504, 1.821)
      coeffient_Durif[, 6] = c(-84.672, 0.176,-0.116, 12.218, 1.295)
      
      if (mode(donnees) == "list")
        indices = colSums(matrix(rep(as.numeric(c(
          1, donnees[, c("lo_taille", "lo_poids", "MD", "long_nagpectorale")]
        )), 6), nrow = 5) * coeffient_Durif)
      
      if (mode(donnees) == "numeric")
        indices = colSums(matrix(rep(as.numeric(c(
          1, donnees[c("lo_taille", "lo_poids", "MD", "long_nagpectorale")]
        )), 6), nrow = 5) * coeffient_Durif)
      
      return(names(which.max(indices)))
    }
    
    f_Pankhurst = function(donnees) {
      return((donnees$MD / 2) ^ 2 * pi / donnees$lo_taille * 100)
    }
  }
)

#TODO develop this
nice_plot_continue <-
  function(nbpoints = 5,
           facteur = "dmer",
           sexe = FALSE,
           transfo_log = FALSE,
           coupure = NULL,
           pankhurst = FALSE,
           finale = FALSE,
           type_largeur = "largeur",
           barplot = TRUE) {
    if (sexe) {
      donnees = selection_finale[selection_finale$maturite_durif == "argentee", ]
    } else {
      donnees = selection_finale
    }
    if (transfo_log) {
      donnees[, facteur] = log(donnees[, facteur])
    }
    maturite = ifelse(pankhurst, "maturite_pankhurst", "maturite_durif")
    maturite = ifelse(finale, "stade_finale", maturite)
    
    if (is.null(coupure))
      coupure = quantile(donnees[, facteur], prob = seq(0, 100, length.out = nbpoints + 1) /
                           100)
    nbpoints = length(coupure) - 1
    
    coupure_mid = data.frame(
      min = NA,
      max = NA,
      milieu = NA,
      largeur = NA,
      nb = NA
    )
    for (i in 1:nbpoints)
      coupure_mid[i, c("min", "max")] = c(coupure[i], coupure[i + 1])
    coupure_mid$milieu = rowMeans(coupure_mid[, c("min", "max")])
    coupure_mid$largeur = coupure_mid$max - coupure_mid$min
    
    if (sexe) {
      prop = table(donnees$sexe_finale, cut(donnees[, facteur], breaks = coupure))
    } else {
      prop = table(donnees[, maturite], cut(donnees[, facteur], breaks = coupure))
    }
    
    coupure_mid$nb = colSums(prop)
    
    prop = round(prop / matrix(
      colSums(prop),
      nrow = nrow(prop),
      ncol = ncol(prop),
      byrow = TRUE
    ) * 100)
    if (sexe) {
      if (barplot) {
        barplot(prop["femelle", ],
                width = coupure_mid[, type_largeur],
                xlab = facteur,
                ylab = "female proportion")
      } else {
        plot(
          coupure_mid$milieu,
          prop["femelle", ],
          xlab = facteur,
          ylab = "female proportion",
          type = "o"
        )
      }
    } else {
      if (barplot) {
        barplot(prop["argentee", ],
                width = coupure_mid[, type_largeur],
                xlab = facteur,
                ylab = "silvering proportion")
      } else {
        plot(
          coupure_mid$milieu,
          prop["argentee", ],
          xlab = facteur,
          ylab = "silvering proportion",
          type = "o"
        )
      }
    }
  }

#TODO develop this
#' Plot graphs for categorical variables
nice_plot_categorielle <-
  function(object,
           facteur = "mois",
           resultat = FALSE) {
    prop_argentee = table(selection_finale$stade_finale, selection_finale[, facteur])
    nb_categorie = colSums(prop_argentee)
    prop_argentee = round(prop_argentee / matrix(
      colSums(prop_argentee),
      nrow = nrow(prop_argentee),
      ncol = ncol(prop_argentee),
      byrow = TRUE
    ) * 100,
    1)
    barplot(prop_argentee["argentee", ], xlab = facteur, ylab = "proportion argentée (%)")
    if (resultat) {
      resultat = matrix(NA,
                        ncol = ncol(prop_argentee),
                        nrow = nrow(prop_argentee) + 1)
      resultat[1:nrow(prop_argentee),] = prop_argentee
      resultat[nrow(resultat),] = nb_categorie
      dimnames(resultat)[[1]] = c(dimnames(prop_argentee)[[1]], "nb")
      dimnames(resultat)[[2]] = dimnames(prop_argentee)[[2]]
      names(dimnames(resultat)) = names(dimnames(prop_argentee))
      return(resultat)
    }
    
    
    unlist_tableau = function(x) {
      nb_ligne = dim(x)
      nb_colonne = 6
      resultat = matrix(nrow = nb_ligne, ncol = nb_colonne)
      rownames(resultat) = names(x)
      colnames(resultat) = c("min", "25%", "median", "mean", "75%", "max")
      for (i in 1:nb_ligne)
        resultat[i, ] = x[[i]]
      return(resultat)
    }
  }

#' Calcules quantile for a subset of countries
#'
#' @param country , Default: NULL
#' @param selection A vector of logical for subsetting
#' @param var the variable to extract
#' @param seq_ the sequence, Default: seq(0, 100, 0.5)
#' @return A vector
#' @rdname quantile_country
#' @export
quantile_country <- function(country = NULL,
                             selection,
                             var,
                             seq_ = seq(0, 100, 0.5)) {
  if (is.null(country)) {
    res <- quantile(table_silv[selection , var],
                    prob = seq_ / 100)
  } else{
    res <-
      quantile(table_silv[selection & table_silv$country == country, var],
               prob = seq_ / 100)
  }
  return(res)
}
#' Calculates quantiles for a variable for all countries and for each country separately
#'
#'
#' @param countryvect Vector of country
#' @param ... Additional parms passed to quantile_country
#' @return A data frame with one column per country
#' @rdname quantile_all
#' @export
quantile_all <- function(countryvect, ...) {
  All <- quantile_country(country = NULL, ...)
  quantile_df <-
    mapply(quantile_country,
           country = c('FR', 'SP', 'PT'),
           MoreArgs = list(...))
  var <- list(...)$seq_
  quantile_df <-
    cbind("var" = var,
          "prob" = names(quantile_df),
          All,
          quantile_df)
  return(data.frame(quantile_df))
}