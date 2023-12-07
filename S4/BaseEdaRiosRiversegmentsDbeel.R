#' @title BaseEdaRiosRiversegmentsDbeel class
#' this class has slots similar to BaseEdaRiosRiversegmentsDbeel but contains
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
#' @slot zonegeo="character" the area of the ccm selected for the analysis (should contain all sea outlets (wso_id corresponding to the area)
#' @slot datadbeel="data.frame" the data from the dbeel
#' @slot datajoindbeel="data.frame" jointable from eda.
#' @slot sourcedatadbeel="data.frame" content of daughter table in the dbeel which contains station name
#' @slot namesourcedatadbeel="character" name of daughter table in the dbeel which contains station name
#' @slot dataprovider="character" name of the dataprovider

#' @slot viewoperation="character" name of the view loaded
#' @example object=new("BaseEdaRiosRiversegmentsDbeel")
setClass(
  Class = "BaseEdaRiosRiversegmentsDbeel",
  representation = representation(
    zonegeo = "character",
    jointable = "character",
    joinschema = "character",
    datadbeel = "data.frame",
    datadbeelsize = "data.frame",
    datajoindbeel = "data.frame",
    sourcedatadbeel = "data.frame",
    prkeystation = "character",
    dataprovider = "character",
    viewoperation = "character",
    viewsize = "character"
  ) ,
  prototype = prototype(),
  contains = "BaseEdaRiosRiversegments"
)



#setValidity("BaseEdaRiosRiversegmentsDbeel",function(object)
#		{
#			browser()
#			if(length(zonegeo)==1) TRUE else ("Multiple zone not developped for this class")
#		})

#' load method for BaseEdaRiosRiversegmentsDbeel , this method will load the usefull layer from the database into data slot
#' but only for the geographical area selected (france) as the ccm is too big
#' will also load table of joined data
#' @note in practise we join ccm<gid>jointable<st_id>sourcedatadbeel<op_id>view_electrofishing
#' @returnType Object of class BaseEdaRiosRiversegmentsDbeel
#' @return BaseEdaRiosRiversegmentsDbeel
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object <- dbeel
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod(
  "loaddb",
  signature = signature("BaseEdaRiosRiversegmentsDbeel"),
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
    con <- DBI::dbConnect(
      drv = RPostgres::Postgres(),
      host = getOption("eda.host"),
      dbname = getOption("eda.dbname"),
      user = getOption("eda.user"),
      password = getOption("eda.password")
    )
    on.exit(dbDisconnect(con))
    # 1/ loading the view electrofishing (viewoperation
    requete <- new("RequeteDBwhere")
    # below how to use sql from a source file
    #con <- file(paste(pgwd,"/EDAcommun/sql/implementation_pose/selectelectrofishing.sql",sep=""))
    #requete@select <- readLines(con) # need a line with nothing at the end of the text
    #close(con)
    requete@select <-
      paste("select * from ", object@viewoperation, sep = "")
    if (length(object@dataprovider) != 0) {
      requete@where <-
        glue::glue_sql(" WHERE ob_dp_name in {object@dataprovider}", .con = con)
    }
    requete <- stacomirtools::query(requete, base)
    object@datadbeel <- requete@query
    cat(paste(
      "data from the view electrofishing loaded:",
      nrow(object@datadbeel),
      "lines\n"
    ))
    # 2 / loading view size
    requete@select <-
      paste("select * from ", object@viewsize, sep = "")
    if (length(object@dataprovider) != 0) {
      requete@where <-
        glue::glue_sql(" WHERE dp_name in {object@dataprovider}", .con = con)
    }
    requete <- connect(requete)
    object@datadbeelsize <- requete@query
    cat(paste(
      "data from the view electrofishing size loaded:",
      nrow(object@datadbeelsize),
      "lines\n"
    ))
    
    
    # 2/ joining data from the jointable
    requete <- new("RequeteDBwhere")
    requete@select <-
      glue::glue_sql("SELECT * FROM ",
                     object@joinschema,
                     ".",
                     object@jointable,
                     .con = con)
    requete <- stacomirtools::query(requete, base)
    object@datajoindbeel <- requete@query
    cat(paste(
      "data from the station river projection  loaded:",
      nrow(object@datajoindbeel),
      "lines\n"
    ))
    
    # 3/ no loading for river.rn_rna
    cat(
      paste(
        "no loading of the riversegment for this class, insert them manually:",
        nrow(object@data),
        "lines\n"
      )
    )
    
    return(object)
  }
)

#' This method will calculate densities using the FSA package
#' @param estimate1pass : should we estimate first pass
#' @returnType Object of class BaseEdaRiosRiversegmentsDbeel
#' @return BaseEdaRiosRiversegmentsDbeel
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object <- dbeel
setMethod(
  "calculatedensities",
  signature = signature("BaseEdaRiosRiversegmentsDbeel"),
  definition = function(object, vvv, estimate1pass = TRUE) {
    if (!"densities" %in% names(vvv))
      vvv$densities <- list()
    vvv$densities[[object@zonegeo]] <- list()
    ele <- object@datadbeel # 16288
    if (!"FSA" %in% installed.packages())
      source("EDACCM/FSA_install_help.R")
    #  CALCULATION OF DENSITIES ---------------------------------------------
    require(FSA)
    ele$NCS <- NA
    ele$LCI <- NA
    ele$UCI <- NA
    ele$p <- NA
    ele$densCS <- NA
    if (!"data_provider" %in% colnames(ele)) {
      ele$data_provider <- ele$ob_dp_name
    }
    # correcting the number of pass
    #TODO correct dbeel
    ele$ef_nbpas[!is.na(ele$nbp2) &
                   (ele$ef_nbpas == 1 & !is.na(ele$ef_nbpas))] <- 2
    ele$ef_nbpas[!is.na(ele$nbp3) &
                   ((ele$ef_nbpas == 1 |
                       ele$ef_nbpas == 2) & !is.na(ele$ef_nbpas))] <-
      2
    ele$nbp2[ele$ef_nbpas == 1] <- NA
    ele$nbp3[ele$ef_nbpas == 1] <- NA
    ele$nbp3[ele$ef_nbpas == 2] <- NA
    ele[rowSums(ele[, c("nbp1", "nbp2", "nbp3")], na.rm = TRUE) == 0, "NCS"] <-
      0
    ele[rowSums(ele[, c("nbp1", "nbp2", "nbp3")], na.rm = TRUE) == 0, "densCS"] <-
      0
    ele[, "totalnumber"] <-
      rowSums(ele[, c("nbp1", "nbp2", "nbp3")], na.rm = TRUE)
    index <- !is.na(ele$nbp2) #If no second passage no calculation
    ele_calc <- subset(ele, index) # 4561
    vvv$densities[[object@zonegeo]]$full_calc_set <-
      table(ele_calc$op_gis_layername)
    ele_noncalc <-
      subset(ele,!index) # 11727 where calculation is not possible
    progres <- winProgressBar(
      title = "progression",
      label = "progression %",
      min = 1,
      max = nrow(ele_calc),
      initial = 1,
      width = 400
    )
    for (i in 1:nrow(ele_calc)) {
      info <-
        sprintf("%d dataset calculation", round(100 * i / nrow(ele_calc)))
      setWinProgressBar(progres, value = i, label = info)
      vec <- ele_calc[i, c("nbp1", "nbp2", "nbp3")]
      vec <- vec[!is.na(vec)]
      if (!all(is.na(vec))) {
        if (sum(vec) == 0) {
          ele_calc$NCS[i] <- 0
        } else {
          p <- removal(vec, method = "CarleStrub")
          ele_calc$NCS[i] <- p$est["No"]
          ele_calc$LCI[i] <- confint(p)[1, 1]
          ele_calc$UCI[i] <- confint(p)[1, 2]
          ele_calc$p[i] <- p$est["p"]
        }
      } else {
        ele_calc$NCS[i] <- NA
      }
    }
    close(progres)
    ele_calc$densCS <- ele_calc$NCS / ele_calc$ef_wetted_area
    
    #  CALCULATION OF DENSITIES IF SINGLE PASS ---------------------------------------------
    
    ## MODEL OF EFFICIENCY
    if (estimate1pass) {
      model_data <- ele_calc
      
      ta <- table(model_data$data_provider)
      # removing all data where less than 10 operations
      tana <- names(ta[ta <= 10])
      model_data <-
        model_data[!model_data$data_provider %in% tana,]
      model_data$source <- model_data$data_provider
      
      model_data$data_provider <-
        as.factor(model_data$data_provider)
      nco <- length(levels(model_data$data_provider))
      # contrast helmert is used so that the intercept provides the general average over all levels...
      contr <- contr.helmert(nco)
      g0 <-
        glm(p ~ data_provider,
            data = model_data,
            contrasts = list(data_provider = contr))
      average_eff <- coefficients(g0)[1]
      levels(model_data$data_provider)
      ele_noncalc$data_provider <-
        as.factor(ele_noncalc$data_provider)
      testincluded <-
        ele_noncalc$data_provider %in% model_data$data_provider
      # pour ceux qui n'ont pas de correspondance dans le jeu de donn�es � pr�dire on met la moyenne
      ele_noncalc$p[!testincluded] <- average_eff
      ele_noncalc$p[testincluded] <-
        predict(g0, newdata = ele_noncalc[testincluded,])
      vvv$densities[[object@zonegeo]]$nb_two_passages <-
        nrow(ele_calc)
      vvv$densities[[object@zonegeo]]$nb_one_passage <-
        nrow(ele_noncalc)
      vvv$densities[[object@zonegeo]]$average_efficiency <-
        average_eff
      vvv$densities[[object@zonegeo]]$glm <- g0
      cat (sprintf("creating the graph, efficiency_per_data_provider.png in %s", imgwd))
      png(
        str_c(imgwd, "efficiency_per_dataprovider.png"),
        7,
        5,
        units = "in",
        res = 300
      )
      g <-
        ggplot(ele_calc) + geom_point(aes(x = data_provider, y = p), position =
                                        "jitter") +
        geom_boxplot(aes(x = data_provider, y = p),
                     alpha = 0.5,
                     fill = greensudo) +
        geom_hline(
          yintercept = vvv$densities$Spain$glm$coefficients["(Intercept)"],
          col = "red",
          lty = 2
        ) +
        #ggthemes::scale_fill_gdocs("data_provider")+
        theme_bw() +
        xlab("data provider") +
        ggpubr::rotate()
      
      print(g)
      dev.off()
      
      # N1 = pN
      # N2 = p(N-N1)= pN-pN1=N1-pN1=N1(1-p)
      # N=N1+N2=N1(2-p)
      ele_noncalc$NCS <- ele_noncalc$nbp1 * (2 - ele_noncalc$p)
      ele_noncalc$densCS <-
        ele_noncalc$NCS / ele_noncalc$ef_wetted_area
      
    }
    ele <- rbind(ele_calc, ele_noncalc)
    
    #			png(str_c(ddatawd,"density_and_densityrecalculated"))
    #			g<-ggplot(ele[!is.na(ele$density),])+geom_jitter(aes(x=density,y=densCS, fill=ob_dp_name),pch=21)+
    #                geom_abline(slope=1)+scale_x_continuous(trans = 'sqrt')+
    #                scale_y_continuous(trans="sqrt")
    #			print(g)
    #			dev.off()
    #          when data from the NCS are 0 or NA are there and there is a density in the SIBIC we use it
    
    
    test0 <-
      ele$NCS == 0 &
      !is.na(ele$NCS) & ele$density > 0 & !is.na(ele$density)
    test1 <- is.na(ele$NCS) & !is.na(ele$density)
    
    sum(test0 | test1) # 1224
    ele$densCS[test0 | test1] <- ele$density[test0 | test1]
    
    #			ggplot(ele)+geom_jitter(aes(x=density,y=densCS, fill=op_gis_layername),pch=21)+
    #                geom_abline(slope=1)+scale_x_continuous(trans = 'sqrt')+
    #                scale_y_continuous(trans="sqrt")
    
    
    test <- ele$ef_nbpas >= 2 & is.na(ele$nbp2)
    test[is.na(test)] <- FALSE
    ele[test, "nbp2"] <- 0
    
    test <- ele$ef_nbpas >= 3 & is.na(ele$nbp3)
    test[is.na(test)] <- FALSE
    ele[test, "nbp3"] <- 0
    
    test = rowSums(ele[, c("nbp1", "nbp2", "nbp3")], na.rm = TRUE) == 0 &
      is.na(ele$totalnumber)
    ele[test, "totalnumber"] <- 0
    object@datadbeel <- ele
    vvv <<- vvv
    return(object)
  }
)


# first rule if no date no data
# second rule when density is not calculable (NCS=NA) but density exists => density
# third rule when NCS= 0 and density from SIBIC > 0 then density from SIBIC


# var : the list of variables for which we will test concurrent models
# originform : the main formula to which var will be appended
# modeltype = either delta or gamma
# ... other arguments passed to gam
fnmodel <- function(var, originform, modeltype, .data, ...){
  # initial checks
  if (length(modeltype)!=1) stop ("modeltype should be of length 1")
  if(!modeltype%in% c("glmbinomial","glmgamma","gamdelta","gamgamma","bamdelta","bamgamma","glmm_lmer")) stop(
        "modeltype should be 'glmbinomial' or 'glmgamma' or 'gamdelta' or 'gamgamma' or 'bamdelta' or 'bamgamma' or 'glmm_lmer' or check yourself in code")
  if (!class(originform)=="character") stop("originform must be of class character")
  if (!class(var)=="character") stop("var form must be of class character")
  if (!"purrr" %in% (.packages())) stop("you should load the purrr package to use this function")
  if (!"broom" %in% (.packages())) stop("you should load the broom package to use this function")
  # Internal functions
  # paste main formula from originform and otherformulas
  fnformula <- function(var,form=originform){
    form <- gsub("\\n","", form)
    form <- gsub("\\t","", form)
    paste0(form, var)
    
  }
  # change character to formula and apply gam
  fngam <- function(textformula, modeltype.=modeltype,...) {
    #browser()
    .formula <- as.formula(textformula)
    if (modeltype.=="gamdelta"){
      cat("Running model for ",textformula,"\n")
      gg <- gam(.formula, data=.data, family = binomial,...)
    } else if (modeltype.=="gamgamma"){
      cat("Running model for ",textformula,"\n")
      #browser() to see why a model is not running
      gg <- gam(.formula, data=.data, family = Gamma(link=log),...)	
    }  else if (modeltype.=="bamdelta"){
      cat("Running bam model for ",textformula,"\n")
      gg <- bam(.formula, data=.data, family = binomial,...)
    } else if (modeltype.=="bamgamma"){
      cat("Running model for ",textformula,"\n")
      #browser() to see why a model is not running
      gg <- bam(.formula, data=.data, family = Gamma(link=log),...)	
    }  else if (modeltype.=="glmbinomial"){
      cat("Running model for ",textformula,"\n")
      #browser() to see why a model is not running
      gg <- glm(.formula, data=.data, family = binomial,...)	
    }   else if (modeltype.=="glmgamma"){
      #browser() 
      gg <- glm(.formula, data=.data, family = Gamma(link=log),...)	
    } else if (modeltype.=="glmm_lmer"){
      cat("Running model for ",textformula,"\n")
      #browser() #to see why a model is not running
      gg <- glmer(.formula, data=.data, family = Gamma(link=log),...)	
    }
    
    else {		
      stop("wrong modeltype")
    }
    
    return(gg)
  }
  # Using "AIC" does not work, I don't know why but I have to build a function....
  fnAIC <- function(.x){
    #browser()
    AIC(.x)
  }
  # main purrr
  
  fnR2<- function(.x){
    #R²c représente la proportion de variance expliquée par les variables fixes ainsi que les effets aléatoires dans un modèle mixte
    #R²m représente la proportion de variance expliquée par les variables fixes dans un modèle mixte, en ignorant les effets aléatoires
    #Le modèle étant un glmer avec famille Gamma(link=log), l'estimation r² lognormal est la plus appropriée
    r.squaredGLMM(.x)["lognormal","R2c"]
  }
  
  if (modeltype!="glmm_lmer"){ #glance() not working for glmer()
    result <- tibble('vartested'=var)	
    result <- result %>%
        mutate(formula=purrr::map_chr(result$vartested,.f=fnformula))  %>% 		 
        mutate(gammodel=purrr::map(formula, ~ possibly(fngam,otherwise='error',quiet=FALSE)(.x))) %>%
        mutate(ismodel=purrr::map_lgl(gammodel, ~ !is.character(.x)))
    finalresult <- bind_rows(
        result %>% filter(ismodel)%>%
            mutate(
                gla = gammodel %>% purrr::map(glance),
                tid = gammodel %>% purrr::map(tidy),
                #aug = gammodel %>% purrr::map(augment),
                AIC = gammodel%>% purrr::map_dbl(fnAIC)),
        result %>% filter(!ismodel)%>%
            mutate(
                gla = as.list(NA),
                tid = as.list(NA),
                #aug = NA,
                AIC = as.numeric(NA)))
    
  } else if (modeltype=="glmm_lmer"){
    result <- tibble('vartested'=var)	
    result <- result %>%
        mutate(formula=purrr::map_chr(result$vartested,.f=fnformula))  %>% 		 
        mutate(gammodel=purrr::map(formula, ~ possibly(fngam,otherwise='error',quiet=FALSE)(.x))) %>%
        mutate(ismodel=purrr::map_lgl(gammodel, ~ !is.character(.x)))
    finalresult <- bind_rows(
        result %>% filter(ismodel)%>%
            mutate(
                #   gla = gammodel %>% purrr::map(glance),
                #   tid = gammodel %>% purrr::map(tidy),
                #aug = gammodel %>% purrr::map(augment),
                AIC = gammodel%>% purrr::map_dbl(fnAIC),
                R2c = gammodel%>% purrr::map_dbl(fnR2)),
        result %>% filter(!ismodel)%>%
            mutate(
                #    gla = as.list(NA),
                #	  tid = as.list(NA),
                #aug = NA,
                AIC = as.numeric(NA),
                R2c = as.numeric(NA)))
  }
  
  cat ("END OF THE TASK ! \n")
  return(finalresult)
  }
