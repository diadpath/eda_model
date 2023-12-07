#' @title BaseEdaRiosRiversegmentsDamTurb class
#' @note daughter class of BaseEdaRios
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @slot data="data.frame" inherited from BaseEda these data will contain the cumulated mortalities
#' @slot baseODBC="character" inherited from BaseEda
#' @slot table the name of the table to load inherited from BaseEda
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot schema="character" the schema name of the table inherited from BaseEda
#' @slot jointable="character" the table to join with the Rios inherited from BaseEdaRios
#' @slot joinschema="character" the schema to join with the Rios inherited from BaseEdaRios
#' @slot traveled_segments the vector of all segments located upstream from dams (inherited from BaseEdaRios but here slightly different)
#' @slot zonegeo="character" the area of the Rios selected for the analysis (should contain all sea outlets (iddrain corresponding to the area)
#' @slot emu="character" if chosen the class will narrow down to this emu, set as.character(NULL) if you don't want to load it
#' @slot basin="character" if chosen the class will narrow down to this basin
#' @slot datadam="data.frame" the data from the dam : inherited from BaseEdaRiosRiversegmentsDam
#' @slot dam_rn_dwn = table joining each dam with the dam downstream : inherited from BaseEdaRiosRiversegmentsDam
#' @slot tablemortalitydam = after the calculation, the table containing mortalities estimated per dam
#' @slot tablemortalityturbine = after the calculation, the table containing mortalities estimated per turbine
#' @slot tablehppdbeel = source data from the dbeel before calculation
#' @slot tableturbinedbeel = source data from the dbeel before calculation
#' @slot tablemortalityturbine = after the calculation, the table containing mortalities estimated per turbine

# #' @slot Riosmortalities=matrix a matrix with segments in line and dam mortalities in column


setClass(
  Class = "BaseEdaRiosRiversegmentsDamTurb",
  representation = representation(
    tablemortalitydam = "data.frame",
    tablemortalityturbine = "data.frame",
    tablehppdbeel = "data.frame",
    tableturbinedbeel = "data.frame"
  ) ,
  prototype = prototype(),
  contains = "BaseEdaRiosRiversegmentsDam"
)

# attention without initialize method calling call next method, this class fails
# if there is an initialize method in the ancestor class then it needs to be redefined...
#TODO check if join_obstruction_rn_downstream is passed to next class
setMethod("initialize", "BaseEdaRiosRiversegmentsDamTurb",
          function(.Object,
                   jointable,
                   joinschema,
                   join_obstruction_rn_downstream,
                   ...) {
            #browser()
            .Object <-
              callNextMethod(
                .Object,
                jointable = jointable,
                joinschema = joinschema,
                join_obstruction_rn_downstream = join_obstruction_rn_downstream,
                ...
              )  # ... passes other arguments to BaseEdaRios Initialize method
            .Object
          })
#showMethods("initialize")
#' load method for BaseEdaRiosRiversegmentsDamTurb
#' loads the data to the tablehppdbeel and tableturbinedbeel
#' @note the table
#' @returnType Object of class BaseEda
#' @return BaseEdaRiosRiversegmentsDamTurb
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com},
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod(
  "loaddb",
  signature = signature("BaseEdaRiosRiversegmentsDamTurb"),
  definition = function(object,
                        base = c(
                          getOption("eda.dbname"),
                          getOption("eda.host"),
                          getOption("eda.port"),
                          getOption("eda.user"),
                          getOption("eda.password")
                        )) {
    #debug object<-turb_rios
    #browser()
    object <- loaddb2(object)
    # loading the data for hpp ------------------------------------
    requete <- new("RequeteDBwhere")
    requete@select <-
      readr::read_file("C:/workspace/EDA/EDAcommun/sql/sudoang/query_hpp_for_BaseEdaRiosTurb.sql")
    requete@select <- gsub("\\n", " ", requete@select)
    requete@select <- gsub("\\t", "", requete@select)
    #requete@select<-gsub("\\r","",requete@select)
    requete <- stacomirtools::query(requete, base)
    object@tablehppdbeel <- requete@query
    cat(paste("hpp data loaded:", nrow(object@tablehppdbeel), "lines\n"))
    # loading the data for turbines ------------------------------------
    requete <- new("RequeteODBCwhere")
    requete@baseODBC <- get(object@baseODBC)
    requete@select <-
      readr::read_file(
        "C:/workspace/EDA/EDAcommun/sql/sudoang/query_turbine_for_BaseEdaRiosTurb.sql"
      )
    requete@select <- gsub("\\n", " ", requete@select)
    requete@select <- gsub("\\t", "", requete@select)
    #requete@select<-gsub("\\r","",requete@select)
    requete <- connect(requete)
    object@tableturbinedbeel <- requete@query
    cat(paste(
      "turbine data loaded:",
      nrow(object@tableturbinedbeel),
      "lines\n"
    ))
    return(object)
  }
)


#' load method for BaseEdaRiosRiversegmentsDamTurb to load flow
#' the flows will be collected from rht and put into the tablehppdbeel slot
#TODO develop the method loadflow for Spain and Porgugal
#' @returnType Object of class BaseEda
#' @return BaseEdaRiosRiversegmentsDamTurb
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com},
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod(
  "loaddbflow",
  signature = signature("BaseEdaRiosRiversegmentsDamTurb"),
  definition = function(object) {
    #debug object<-turb_rios
    #browser()
    con <- DBI::dbConnect(
      drv = RPostgres::Postgres(),
      host = getOption("eda.host"),
      dbname = getOption("eda.dbname"),
      user = getOption("eda.user"),
      password = getOption("eda.password")
    )
    
    if (nrow(object@tablehppdbeel) == 0)
      stop("You should load the turbine data using loaddb first")
    
    # loading the  hpp------------------------------------
    
    # the hpp table conveniently stores the idsegment in column idsegmentsource ...
    # we just remove lines with na
    
    hpp_on_their_segments <-
      object@tablehppdbeel[!is.na(object@tablehppdbeel$idsegmentsource), c("op_id",  "idsegmentsource")]
    idsegment <- hpp_on_their_segments$idsegmentsource
    requete <- new("RequeteDBwhere")
    select <-
      readr::read_file(
        "C:/workspace/EDA/EDAcommun/sql/sudoang/query_classified_flow_for_BaseEdaRiosTurb.sql"
      )
    query <- glue::glue_sql(select, ' ({idsegment*})', .con = con)
    dbDisconnect(con)
    requete@select <- query
    requete <- stacomirtools::query(requete, base)
    flow <- requete@query
    object@tablehppdbeel <-
      left_join(object@tablehppdbeel,
                flow,
                by = c("idsegmentsource" = "idsegment"))
    cat(paste("flow data loaded:", nrow(object@tablehppdbeel), "lines\n"))
    return(object)
  }
)


#' method to calculate turbine mortalities
#' calculates mortality at dam level and at turbine level
#' @note the table
#' @returnType Object of class BaseEda
#' @return BaseEdaRiosRiversegmentsDamTurb
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com},
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod(
  "turbine_mortality",
  signature = signature("BaseEdaRiosRiversegmentsDamTurb"),
  definition = function(object,
                        size_table_eel = NULL,
                        size_table_sat = NULL,
                        middle_class_eel = c(0.5, 0.7, 0.9),
                        middle_class_sat = c(0.15, 0.18)) {
    #debug object<-turb_rios
    #=========================================
    # Initialize data from the object
    #========================================
    
    turbine <- object@tableturbinedbeel
    hpp <- object@tablehppdbeel
    hpp$op_id_pere <-
      hpp$op_id # par d�faut l'ouvrage p�re est lui meme
    hpp$op_id_pere[!is.na(hpp$op_op_id)]	<-
      hpp$op_op_id[!is.na(hpp$op_op_id)]
    hpp_turb <-
      inner_join(hpp, turbine, by = c("hpp_id" = "turb_hpp_id"))
    
    
    # TODO FIND BETTER VALUES FOR MIDDLE CLASS AND PROPORTIONS
    #			if (is.null(size_table_eel)) size_table_eel<-	data.frame(
    #						"3 - [300-450["=rep(0.25,nrow(hpp_turb)),
    #						"4 - [450-600["=rep(0.25,nrow(hpp_turb)),
    #						"5 - [600-750["=rep(0.25,nrow(hpp_turb)),
    #						">=750"=rep(0.25,nrow(hpp_turb)))
    if (is.null(size_table_eel))
      size_table_eel <-	data.frame(
        "50" = rep(1 / 3, nrow(hpp_turb)),
        "70" = rep(1 / 3, nrow(hpp_turb)),
        "90" = rep(1 / 3, nrow(hpp_turb))
      )
    stopifnot(ncol(size_table_eel) == length(middle_class_eel))
    # these must be proportions :
    stopifnot(all(round(rowSums(size_table_eel)) == 1))
    if (is.null(size_table_sat))
      size_table_sat <-	data.frame("15" = rep(1 / 2, nrow(hpp_turb)),
                                   "18" = rep(1 / 2, nrow(hpp_turb)))
    stopifnot(ncol(size_table_sat) == length(middle_class_sat))
    # these must be proportions :
    stopifnot(all(round(rowSums(size_table_sat)) == 1))
    
    #=========================================
    # Missing data treatment (initialisation and treatment function)
    #========================================
    
    hpp_turb$typecalca <- NA
    hpp_turb$typecalcs <- NA
    # function to update missing values code if 2_1 and 2_2 will get 2_12
    # along the script we will have vectors of index for reindexing, these will be used to set
    # missing data
    
    
    # Vectors to qualify data
    # 1= (full) all data are available for calculations
    # 2= (supplementary assumption)
    # 2_1 equiment_flow, assumption the turbines have equal flow and turbine flow missing is replaced by hpp max turbine flow
    # 2_2 blades if the number of blades is not there add missing blades
    #TODO update table values
    # 3= (Mean.) average per type of turbine
    # 4= (Mean.) Average all types : we don't know the type of turbines
    
    # values will be separated by & (between large categories and _ to separate categories and subcateries and + within subcategories
    #			update_code(c("2_1",NA,"3"),"4_2") #"2_1&4_2" "4_2"     "3&4_2"
    #			update_code(c("2_1",NA,"3"),"2_2") #"2_1+2" "2_2"   "3&2_2"
    
    update_code <- function(vector, value) {
      if (all(is.na(vector))) {
        vector <- value
        return(vector)
      }
      # vector <-c("2_1",NA,"1"); value <-"2_2"
      if (nchar(value) > 1 &
          !grepl("_", value))
        stop ("value length > 1 should contain an underscore")
      vectorcodelevel1 <- sapply(strsplit(vector, "_"), function(x)
        x[1])
      vectorcodelevel1[is.na(vectorcodelevel1)] <-
        "NA" # will not be used but avoid NA
      valuecodelevel1 <- strsplit(value, "_")[[1]][1]
      valuecodelevel2 <- strsplit(value, "_")[[1]][2]
      vector[!is.na(vector) & vectorcodelevel1 %in% valuecodelevel1] <-
        paste0(vector[!is.na(vector) &
                        vectorcodelevel1 %in% valuecodelevel1], "+", valuecodelevel2)
      vector[!is.na(vector) &
               !vectorcodelevel1 %in% valuecodelevel1] <-
        paste0(vector[!is.na(vector) &
                        !vectorcodelevel1 %in% valuecodelevel1], "&", value)
      # if nothing yet in vector just put the value
      vector[is.na(vector)] <- value
      return(vector)
    }
    
    
    #==========================================
    # Number of turbine per HPP
    #==========================================
    
    tab_nb_turbines <- as.data.frame(table(hpp_turb$op_id_pere))
    colnames(tab_nb_turbines) <- c("op_id_pere", "nb_turbine_entree")
    if ("nb_turbine_entree" %in% colnames(hpp_turb)) {
      hpp_turb <- hpp_turb[, -match("nb_turbine_entree", colnames(hpp_turb))]
    }
    hpp_turb <-
      merge(
        hpp_turb,
        tab_nb_turbines,
        by = "op_id_pere",
        all.x = TRUE,
        all.y = FALSE
      )
    rm(tab_nb_turbines)
    
    #==========================================
    # Change types to only five types from types in dbeel
    #==========================================
    
    level_key <- c(
      "242" = "Kaplan",
      "243" = "Other",
      "244" = "Francis",
      "245" = "Francis",
      "246" = "Kaplan",
      "247" = "Kaplan",
      #Kaplan not specified
      "248" = "Pelton",
      "249" = "Kaplan",
      # Reversible
      "250" = "Kaplan",
      #Turbine type;Kaplan (model of S-turbine)
      "251" = "Kaplan",
      #Turbine with fixed blade propeller and horizontal axis
      "252" = "Other",
      #Turbine type;Unknown
      "253" = "Kaplan",
      #Turbine type;Vertical axis Kaplan
      "254" = "Francis",
      #Turbine type;Francis without volute
      "255" = "Francis",
      #Turbine type;Francis (spiral case)
      "256" = "Pelton",
      #Turbine type;Banki-Michell (cross-flow)
      "257" = "Ichtyocompatible",
      #Turbine type;VLH
      "258" = "Ichtyocompatible",
      #Turbine type;Archimedean screw turbine
      "259" = "Wheel",
      #Turbine type;Water wheel turbine (aqualienne)
      "260" = "Wheel",
      #Turbine type;Water wheel turbine (others)
      "261" = "Other"
    )   #Turbine type;Propeller unspecified
    hpp_turb$typ_turbine_calcul <- NA # initialize variable
    hpp_turb$typ_turbine_calcul <-
      recode(hpp_turb$turb_turbine_type_no_id,!!!level_key)
    
    
    # if the turbines is "other" and there is a mitigation measure at dam level saying Fish friendly turbine
    # and we are in France
    # then the type of turbine passes to VLH
    hpp_turb$typ_turbine_calcul[is.na(hpp_turb$typ_turbine_calcul)] <-
      "Other"
    test <- hpp_turb$op_gis_layername == "roe" &
      hpp_turb$mitigation_measure_no_id == 283 &
      !is.na(hpp_turb$mitigation_measure_no_id) &
      hpp_turb$typ_turbine_calcul == "Other"
    if (sum(test) > 0) {
      cat(
        paste(hpp_turb$id_original[test], collapse = ","),
        "\n",
        paste(hpp_turb$hpp_name[test], collapse = ",\n"),
        "\n =>  dams considered with VLH"
      )
      hpp_turb$typ_turbine_calcul[test] <- "Ichtyocompatible"
    }
    #==========================================
    # flow (2_1)
    #==========================================
    # The flow in the turbine, correspond the the maximum flow in the turbine
    # but may correspond to equipment flow divided by the number of turbines, when information is missing
    
    naturbQ <- is.na(hpp_turb$turb_max_turbine_flow)
    nahppQ <- is.na(hpp_turb$hpp_turb_max_flow)
    hpp_turb$q_max_q_equipement[!naturbQ] <-
      hpp_turb$turb_max_turbine_flow[!naturbQ]
    test_not <-
      naturbQ &
      !nahppQ # when turbine flow is not there but we have max turbine flow at the dam
    hpp_turb$q_max_q_equipement[test] <-
      hpp_turb$hpp_turb_max_flow[test] / hpp_turb$nb_turbine_entree[test]
    hpp_turb$typecalca[test] <-
      update_code(hpp_turb$typecalca[test], "2_1")
    hpp_turb$typecalcs[test] <-
      update_code(hpp_turb$typecalcs[test], "2_1")
    
    
    #==========================================
    # Number of blades (2_2)
    #==========================================
    # Turbines Kaplan for blade if missing values then 4 blades
    
    test_missing_blades_kaplan <-
      hpp_turb$typ_turbine_calcul == "Kaplan" &
      is.na(hpp_turb$turb_nb_blades)
    hpp_turb[test_missing_blades_kaplan, "typecalca"] <-
      update_code(hpp_turb[test_missing_blades_kaplan, "typecalca"], "2_2")
    hpp_turb[test_missing_blades_kaplan, "typecalcs"] <-
      update_code(hpp_turb[test_missing_blades_kaplan, "typecalcs"], "2_2")
    hpp_turb[which(hpp_turb$typ_turbine_calcul == "Kaplan" &
                     is.na(hpp_turb$turb_nb_blades)), "turb_nb_blades"] <- 4
    
    #==========================================
    # Missing equiment flow (2_3)
    #==========================================
    # TODO check if we do this
    #Pour les barrages en auto-consommation on met en d�bit d'�quipement la moyenne des d�bits d'�quipement o� on a les donn�es
    # this information is not available in our database
    #			hpp_turb[hpp_turb$autoconso_ou_production==1&is.na(hpp_turb$q_max_q_equipement)&!is.na(hpp_turb$autoconso_ou_production),"typecalca"]<-2
    #			hpp_turb[hpp_turb$autoconso_ou_production==1&is.na(hpp_turb$q_max_q_equipement)&!is.na(hpp_turb$autoconso_ou_production),"typecalcs"]<-2
    #			hpp_turb[hpp_turb$autoconso_ou_production==1&is.na(hpp_turb$q_max_q_equipement)&!is.na(hpp_turb$autoconso_ou_production),"q_max_q_equipement"]<-mean(hpp_turb[hpp_turb$autoconso_ou_production==1,"hpp_turb_max_flow"],na.rm=TRUE)/hpp_turb[hpp_turb$autoconso_ou_production==1&is.na(hpp_turb$q_max_q_equipement)&!is.na(hpp_turb$autoconso_ou_production),"nb_turbine_entree"]
    
    #Pour les barrages en production on met un Qe=75% du module
    
    #      test_missing_q_max_q_equipement <- is.na(hpp_turb$q_max_q_equipement)
    #			hpp_turb[hpp_turb$autoconso_ou_production==2&is.na(hpp_turb$q_max_q_equipement)
    #							&!is.na(hpp_turb$autoconso_ou_production),"typecalca"]<-2
    #			hpp_turb[hpp_turb$autoconso_ou_production==2&is.na(hpp_turb$q_max_q_equipement)
    #							&!is.na(hpp_turb$autoconso_ou_production),"typecalcs"]<-2
    #			hpp_turb[hpp_turb$autoconso_ou_production==2&is.na(hpp_turb$q_max_q_equipement)
    #							&!is.na(hpp_turb$autoconso_ou_production),"q_max_q_equipement"] <-(0.75*hpp_turb[hpp_turb$autoconso_ou_production==2&is.na
    #										(hpp_turb$q_max_q_equipement)&!is.na(hpp_turb$autoconso_ou_production)
    #								,"module"])  /hpp_turb[hpp_turb$autoconso_ou_production==2&is.na
    #									(hpp_turb$q_max_q_equipement)&!is.na(hpp_turb$autoconso_ou_production),"nb_turbine_entree"]
    
    #==================================================================================================
    # Turbine diameter recalculation (2_4) (2_5)
    #
    # The diameter of turbines wheel has been calculated with two formulas (Gomes et Larinier, 2008)
    # without flow we are sur to get NA for mortality
    # diameter_mc = diameter measured or calculated
    #************************************************************************************************
    hpp_turb$diameter_mc <- hpp_turb$turb_diameter
    test1 <- is.na(hpp_turb$turb_diameter) &
      hpp_turb$typ_turbine_calcul == "Kaplan" &
      !is.na(hpp_turb$turb_rotation_speed) &
      !is.na(hpp_turb$q_max_q_equipement)
    test2 <- is.na(hpp_turb$turb_diameter) &
      hpp_turb$typ_turbine_calcul == "Kaplan" &
      is.na(hpp_turb$turb_rotation_speed) &
      !is.na(hpp_turb$q_max_q_equipement)
    hpp_turb$diameter_mc[test1] <-
      (3.82 * hpp_turb$turb_rotation_speed ^ (-0.307) * hpp_turb$q_max_q_equipement ^
         0.328)[test1]
    hpp_turb$diameter_mc[test2] <-
      (0.618 * hpp_turb$q_max_q_equipement ^ 0.408)[test2]
    hpp_turb[test1, "typecalcs"] <-
      update_code(hpp_turb[test1, "typecalcs"], "2_4")
    hpp_turb[test1, "typecalca"] <-
      update_code(hpp_turb[test1, "typecalca"], "2_4")
    hpp_turb[test2, "typecalcs"] <-
      update_code(hpp_turb[test2, "typecalcs"], "2_5")
    hpp_turb[test2, "typecalca"] <-
      update_code(hpp_turb[test2, "typecalca"], "2_5")
    # hpp_turb$typecalca
    #==========================================
    # Dam_height (2_6)
    #==========================================
    #***********************************************************************************************
    # If the height is not given in turbine table, we collect from dam level
    #************************************************************************************************
    
    test_missing_height <-
      is.na(hpp_turb$turb_hpp_height) &
      !is.na(hpp_turb$po_obstruction_height)
    hpp_turb$turb_hpp_height[test_missing_height] <-
      hpp_turb$po_obstruction_height[test_missing_height]
    hpp_turb[test_missing_height, "typecalcs"] <-
      update_code(hpp_turb[test_missing_height, "typecalcs"], "2_6")
    hpp_turb[test_missing_height, "typecalca"] <-
      update_code(hpp_turb[test_missing_height, "typecalca"], "2_6")
    
    #==========================================
    # Rotation speed Francis (2_7)
    #==========================================
    
    # Source devalpomi, recalculating rotation speed from dam's height
    testrotation <-
      is.na(hpp_turb$turb_rotation_speed) &
      hpp_turb$typ_turbine_calcul == "Francis" &
      !is.na(hpp_turb$turb_hpp_height)
    hpp_turb$turb_rotation_speed[testrotation] <-
      71.725 + log(hpp_turb$turb_hpp_height[testrotation]) * 43.776
    hpp_turb[testrotation, "typecalcs"] <-
      update_code(hpp_turb[testrotation, "typecalcs"], "2_7")
    hpp_turb[testrotation, "typecalca"] <-
      update_code(hpp_turb[testrotation, "typecalca"], "2_7")
    
    
    #==========================================
    # diameter Francis (2_8)
    #==========================================
    
    testdiam <-
      is.na(hpp_turb$diameter_mc) &
      hpp_turb$typ_turbine_calcul == "Francis" &
      !is.na(hpp_turb$turb_hpp_height)
    hpp_turb$diameter_mc[testdiam] <-
      pmin(0.26 * hpp_turb$turb_hpp_height[testdiam], 2.5)
    hpp_turb[testdiam, "typecalcs"] <-
      update_code(hpp_turb[testdiam, "typecalcs"], "2_8")
    hpp_turb[testdiam, "typecalca"] <-
      update_code(hpp_turb[testdiam, "typecalca"], "2_8")
    
    
    
    #========================================
    #========================================
    # SALMON MORTALITIES
    #========================================
    #========================================
    
    
    
    
    
    #==========================================
    # Formula for salmon
    # 3_1 Bosc_Larinier_2000
    # 3_2 Larinier_Dartiguelongue_1989 or "Larinier_Travade_2002"
    # 3_3 Default for Pelton or VLH
    #==========================================
    
    
    hpp_turb$mortality_smolt <- smolt_mortality_allsize(
      size_table = size_table_sat,
      middle_class = middle_class_sat,
      Dr = hpp_turb$diameter_mc,
      nbblade = hpp_turb$turb_nb_blades,
      typ = hpp_turb$typ_turbine_calcul,
      H = hpp_turb$turb_hpp_height,
      N = hpp_turb$turb_rotation_speed,
      Q = hpp_turb$q_max_q_equipement,
      formulek = "Bosc_Larinier_2000",
      formulef = "Bosc_Larinier_2000",
      return_type = "vector"
    )
    
    hpp_turb$typecalcs[is.na(hpp_turb$typecalcs) &
                         !is.na(hpp_turb$mortality_smolt)] <- 1
    # Kaplan
    indexk <-
      hpp_turb$typ_turbine_calcul == "Kaplan" &
      !is.na(hpp_turb$diameter_mc) & !is.na(hpp_turb$turb_nb_blades)
    hpp_turb[indexk, "typecalcs"] <-
      update_code(hpp_turb[indexk, "typecalcs"], "3_1")
    
    # Francis
    indexf <-
      hpp_turb$typ_turbine_calcul == "Francis" &
      !is.na(hpp_turb$turb_hpp_height) &
      !is.na(hpp_turb$diameter_mc) & !is.na(hpp_turb$turb_rotation_speed)
    hpp_turb[indexf, "typecalcs"] <-
      update_code(hpp_turb[indexf, "typecalcs"], "3_2")
    
    # Other
    indexo <-
      hpp_turb$typ_turbine_calcul %in% c("Pelton", "Ichtyocompatible") &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb[indexo, "typecalcs"] <-
      update_code(hpp_turb[indexo, "typecalcs"], "3_3")
    
    #==========================================
    #==========================================
    # EEL MORTALITIES CALCULATIONS
    #==========================================
    #==========================================
    #==========================================
    # Eel mortalities Gomes and larinier 2008 QND=3_4 QN=3_5  ND=3_6 francis=3_7 other turbines=3_8
    #==========================================
    
    hpp_turb$q_vit_dia <- ""
    idxQND <-
      !is.na(hpp_turb$q_max_q_equipement) &
      !is.na(hpp_turb$turb_rotation_speed) & !is.na(hpp_turb$diameter_mc)
    hpp_turb$q_vit_dia[idxQND] <- "QND"
    
    idxQN <-
      !is.na(hpp_turb$q_max_q_equipement) &
      !is.na(hpp_turb$turb_rotation_speed) & is.na(hpp_turb$diameter_mc)
    hpp_turb$q_vit_dia[idxQN] <- "QN"
    
    idxND <-
      is.na(hpp_turb$q_max_q_equipement) &
      !is.na(hpp_turb$turb_rotation_speed) & !is.na(hpp_turb$diameter_mc)
    hpp_turb$q_vit_dia[idxND] <- "ND"
    
    
    hpp_turb$mortality_eel <- eel_mortality_allsize(
      size_table = size_table_eel,
      middle_class = middle_class_eel,
      Dr =  hpp_turb$diameter_mc,
      H = hpp_turb$turb_hpp_height,
      N = hpp_turb$turb_rotation_speed,
      Q = hpp_turb$q_max_q_equipement,
      QND = hpp_turb$q_vit_dia,
      typ = hpp_turb$typ_turbine_calcul,
      return_type = "vector"
    )
    
    hpp_turb$typecalca[is.na(hpp_turb$typecalca) &
                         !is.na(hpp_turb$mortality_eel)] <- 1
    indexk <-
      hpp_turb$typ_turbine_calcul == "Kaplan" &
      !is.na(hpp_turb$diameter_mc) & !is.na(hpp_turb$turb_nb_blades)
    hpp_turb[idxQND &
               indexk, "typecalca"] <-
      update_code(hpp_turb[idxQND & indexk, "typecalca"], "3_4")
    hpp_turb[idxQN &
               indexk, "typecalca"] <-
      update_code(hpp_turb[idxQN & indexk, "typecalca"], "3_5")
    hpp_turb[idxND &
               indexk, "typecalca"] <-
      update_code(hpp_turb[idxND & indexk, "typecalca"], "3_6")
    indexf <-
      hpp_turb$typ_turbine_calcul == "Francis" &
      !is.na(hpp_turb$turb_hpp_height) &
      !is.na(hpp_turb$diameter_mc) & !is.na(hpp_turb$turb_rotation_speed)
    indexo <-
      hpp_turb$typ_turbine_calcul %in% c("Pelton", "Ichtyocompatible") &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb[indexf, "typecalca"] <-
      update_code(hpp_turb[indexf, "typecalca"], "3_7")
    hpp_turb[indexo, "typecalca"] <-
      update_code(hpp_turb[indexo, "typecalca"], "3_8")
    
    #==========================================
    #==========================================
    # Replacing missing with average values
    #==========================================
    #==========================================
    mean_per_type <- hpp_turb %>%
      select(typ_turbine_calcul, mortality_smolt, mortality_eel) %>%
      group_by(typ_turbine_calcul) %>%
      summarize(
        mean_smolt = mean(mortality_smolt, na.rm = TRUE),
        mean_eel = mean(mortality_eel, na.rm = TRUE),
        sd_smolt = sd(mortality_smolt, na.rm = TRUE),
        sd_eel = sd(mortality_eel, na.rm = TRUE)
      )
    mean_global <-
      hpp_turb %>% select(typ_turbine_calcul, mortality_smolt, mortality_eel) %>%
      filter(typ_turbine_calcul != "Ichtyocompatible") %>%
      summarize(
        mean_smolt = mean(mortality_smolt, na.rm = TRUE),
        mean_eel = mean(mortality_eel, na.rm = TRUE),
        sd_smolt = sd(mortality_smolt, na.rm = TRUE),
        sd_eel = sd(mortality_eel, na.rm = TRUE)
      )
    
    #==========================================
    # Average values kaplan 4_1
    #==========================================
    # smolt
    index_recalc_sk2 <-
      is.na(hpp_turb$mortality_smolt) &
      hpp_turb$typ_turbine_calcul == "Kaplan" &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb$mortality_smolt[index_recalc_sk2] <-
      as.numeric(mean_per_type[mean_per_type$typ_turbine_calcul == "Kaplan", "mean_smolt"])
    hpp_turb[index_recalc_sk2, "typecalcs"] <-
      update_code(hpp_turb[index_recalc_sk2, "typecalcs"], "4_1")
    
    # eel
    index_recalc_ak2 <-
      is.na(hpp_turb$mortality_eel) &
      hpp_turb$typ_turbine_calcul == "Kaplan" &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb$mortality_eel[index_recalc_ak2] <-
      as.numeric(mean_per_type[mean_per_type$typ_turbine_calcul == "Kaplan", "mean_eel"])
    hpp_turb[index_recalc_ak2, "typecalca"] <-
      update_code(hpp_turb[index_recalc_ak2, "typecalca"], "4_1")
    
    #==========================================
    # Average values francis 4_2
    #==========================================
    
    # smolt
    index_recalc_sf2 <-
      is.na(hpp_turb$mortality_smolt) &
      hpp_turb$typ_turbine_calcul == "Francis" &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb$mortality_smolt[index_recalc_sf2] <-
      as.numeric(mean_global[mean_per_type$typ_turbine_calcul == "Francis", "mean_smolt"])
    hpp_turb[index_recalc_sf2, "typecalcs"] <-
      update_code(hpp_turb[index_recalc_sf2, "typecalcs"], "4_2")
    
    # eel
    index_recalc_af2 <-
      is.na(hpp_turb$mortality_eel) &
      hpp_turb$typ_turbine_calcul == "Francis" &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb$mortality_eel[index_recalc_af2] <-
      as.numeric(mean_per_type[mean_per_type$typ_turbine_calcul == "Francis", "mean_eel"])
    hpp_turb[index_recalc_af2, "typecalca"] <-
      update_code(hpp_turb[index_recalc_af2, "typecalca"], "4_2")
    
    #==========================================
    # Average values All 4_3
    #==========================================
    
    # smolt
    index_recalc_sa2 <-
      is.na(hpp_turb$mortality_smolt) &
      (is.na(hpp_turb$typ_turbine_calcul) |
         hpp_turb$typ_turbine_calcul == "Other")
    hpp_turb$mortality_smolt[index_recalc_sa2] <-
      as.numeric(mean_global$mean_smolt)
    hpp_turb[index_recalc_sa2, "typecalcs"] <-
      update_code(hpp_turb[index_recalc_sa2, "typecalcs"], "4_3")
    
    # eel
    index_recalc_aa2 <-
      is.na(hpp_turb$mortality_eel) &
      (is.na(hpp_turb$typ_turbine_calcul) |
         hpp_turb$typ_turbine_calcul == "Other")
    hpp_turb$mortality_eel[index_recalc_aa2] <-
      as.numeric(mean_global$mean_eel)
    hpp_turb[index_recalc_aa2, "typecalca"] <-
      update_code(hpp_turb[index_recalc_aa2, "typecalca"], "4_3")
    
    
    #==========================================
    # Grids 5
    #==========================================
    
    
    
    indx_grillefine <-
      !is.na(hpp_turb$hpp_bar_rack_space) & hpp_turb$hpp_bar_rack_space <= 20
    hpp_turb$typecalca[indx_grillefine] <- 5
    hpp_turb$typecalcs[indx_grillefine] <- 5
    hpp_turb[indx_grillefine, "mortality_eel"] <- 0
    hpp_turb[indx_grillefine, "mortality_smolt"] <- 0
    
    
    #			hpp_turb$typecalca[indx_enservice]<-6
    #			hpp_turb$typecalcs[indx_enservice]<-6
    #			hpp_turb[indx_enservice,"mortalite_ang"]<-0
    #			hpp_turb[indx_enservice,"mortalite_sat"]<-0
    
    object@tablemortalityturbine <- hpp_turb
    
    #==========================================
    # Treatment per dam
    #==========================================
    
    tablemortalitydam <-
      hpp_turb %>% select(op_id_pere,
                          mortality_eel,
                          mortality_smolt,
                          q_max_q_equipement) %>%
      group_by(op_id_pere) %>%
      mutate(q_max_q_equipement = {
        mask = is.na(q_max_q_equipement)
        replace(q_max_q_equipement, mask, 1)
      })  %>%
      summarize(
        mortality_eel = sum(mortality_eel * q_max_q_equipement) / sum(q_max_q_equipement),
        qtottal = sum(q_max_q_equipement)
      )
    
    # finish and give one value per dam
    
    object@tablemortalitydam <- tablemortalitydam
    return(object)
  }
)



















#' This method will get upstream id_drain from EDA for a given drain
#' @returnType object of class BaseEdaRiosmodel
#' @return BaseEdaRiosmodel
#' @author cedric.briand
#' for debug object<-BaseEdaRiosRiversegmentsDamTurb #object<-ba
#' id_drain_=119020 #BAIGTS
setMethod(
  "upstream_segments",
  signature = signature("BaseEdaRiosRiversegmentsDamTurb"),
  definition = function(object) {
    vecteur_id_drain <- object@dataturb$id_drain
    #vecteur_id_drain<-vecteur_id_drain[!is.na(vecteur_id_drain)]
    requete <- new("RequeteODBC")
    requete@open <- TRUE
    requete@baseODBC <-
      baseODBCdevalpomi # baseODBCRios change 2013 call on lb only
    nligne <- length(vecteur_id_drain)
    # I load the data in a matrix of vector with one column
    patemat <- matrix(list(), nrow = nligne, ncol = 1)
    progres <- winProgressBar(
      title = "progression upstream_segments",
      label = paste("progression",
                    min = 0,
                    max = 1),
      initial = 0,
      width = 400
    )
    for (i in 1:nligne) {
      id_drain <- vecteur_id_drain[i]
      requete@sql <-
        str_c('select Rios.upstream_segments(', id_drain, ');')
      requete <- connect(requete)
      patemat[i, 1][[1]] <- requete@query[, 1]
      len <- length(requete@query[, 1])
      setWinProgressBar(progres,
                        i / nligne,
                        label = str_c("sgcur :", id_drain, "(", len, ")  n=", i, "/", nligne))
    }
    odbcCloseAll()
    close(progres)
    object@datadam <- patemat
    rm(patemat)
    return(object)
  }
)



#' exportshape for BaseEdaRiosRiversegmentsDamTurb
#' @note create a txt script for shp2pgsql and returns the shape corresponding to the whole bv
#' @returnType Object of class BaseEdapate
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}, Celine Jouanin \email{celine.jouanin@@irstea.fr}
#' for debug object<-BaseEdaRiosRiversegmentsDamTurb (from main_Rios_result.R)
#' bv<-"Gave de Pau-Oloron"
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod(
  "exportshape",
  signature = signature("BaseEdaRiosRiversegmentsDamTurb"),
  definition = function(object,
                        bv,
                        id_drain_aval = NULL,
                        base = c(
                          getOption("eda.dbname"),
                          getOption("eda.host"),
                          getOption("eda.port"),
                          getOption("eda.user"),
                          getOption("eda.password")
                        )) {
    if (is.null(id_drain_aval)) {
      #calcul du drain mer
      vecteur_id_drain <-
        object@data$id_drain[object@data$bv == bv & !is.na(object@data$bv)]
      my_id_drain <- vecteur_id_drain[1]
      requete <- new("RequeteDB")
      # on a besoin que de la premi�re (toutes sont dans le bassin
      requete@sql <-
        str_c('SELECT Rios.sea_riversegment(', my_id_drain, ');')
      requete <- stacomirtools::query(requete, base)
      id_drain_entree <- requete@query[1, 1]
      # Remplacement des id_drain mer par les id_drains interm�diaires pour les bv amont
      if (bv %in% "AdourSaufPau")
        id_drain_entree <- 118514
      if (bv %in% "Dronne")
        id_drain_entree <- 105792
      if (bv %in% "Gave de Pau-Oloron")
        id_drain_entree <- 118612
      if (bv %in% "Mayenne")
        id_drain_entree <- 213048
      
    } else {
      id_drain_entree <- id_drain_aval
    }
    bvnom <- substr(bv, 1, 3)
    path <- str_c(shpwd, bvnom)
    sql <-
      str_c(
        "select id_drain,ST_transform(ST_SimplifyPreserveTopology(the_geom,50),4326) as the_geom from Rios.Riosvs2_loirebretagne where id_drain in (select Rios.upstream_segments(",
        id_drain_entree,
        ")) or id_drain=",
        id_drain_entree,
        " ;"
      )
    cmd <-
      str_c(
        "pgsql2shp -f $",
        path,
        "$ -h w3.eptb-vilaine.fr -p 5432 -u postgres -g the_geom -r -k ouvragelb $",
        sql,
        "$"
      )
    cat(
      "commande a lancer dans une console dos : remplacer $ par doublequote et virer les quote debut et fin :\n"
    )
    cat(cmd)
    return(object)
  }
)

#' map method for BaseEdaRiosRiversegmentsDamTurb
#' @note first load the shp corresponding to bv, should have  been created by shp2pgsql expotrshape method
#' argument typesortie is there as there can only be one graph per code schunk for sweave
#' zoom=coefficient google to get maps
#' sortie1=>4 graphes TRUE / FALSE
#' midpoint= milieu de pred
#' loct coefficients de positionnement de la l�gende des percentiles, pour sortie3 (effectifs)
#' d�callage en % par rapport au bas et � la gauche
#' locnb localisation de la l�gende pour les nb
#' loctx localisation de la l�gende pour les tx
#' locsumnb localisation de la somme pour les
#' # guidetx = "horizontal" si on veut la l�gende horizontale
#' @returnType Object of class BaseEdapate
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}, Celine Jouanin \email{celine.jouanin@@irstea.fr}
#' for debug object<-BaseEdaRiosRiversegmentsDamTurb (from main_Rios_result.R)
#' object<-ba
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod(
  "map",
  signature = signature("BaseEdaRiosRiversegmentsDamTurb"),
  definition = function(object,
                        bv,
                        id_roe,
                        legendlocation = "topright",
                        titlelegend = "Nb ang. (quantiles)",
                        espece = "anguilles argent�es",
                        zoom = 8,
                        sortie1 = TRUE,
                        sortie2 = TRUE,
                        sortie3 = TRUE,
                        sortie4 = TRUE,
                        loct = c(0.4, 0.5),
                        locnb = c(0.9, 0.6),
                        loctx = c(0.1, 0.25),
                        coltx = "white",
                        locsumnb = c(0.6, 0.95),
                        locsumtx = c(0.8, 0.95),
                        guidetx = "vertical",
                        mycut = NULL,
                        width = 7,
                        height = 7) {
    graphics.off()
    #charger shape barrage, reduire aux barrages du bv
    bvnom <-
      substr(bv, 1, 3) #select the first three characters of each name
    #cat(str_c("1- loading data corresponding to the shapefile : ",bv," named ",bvnom,".shp \n" ))
    bv_layer <-
      readOGR(
        dsn = str_c(shpwd, bvnom, ".shp"),
        layer = bvnom,
        verbose = FALSE
      )
    # il y a un probl�me avec les noms du SpatialLines
    # les id du shape sont utilis�s comme identifiants
    #bv_layer<-spChFIDs(bv_layer, as.character(bv_layer@data$id_drain))
    bv_layer@data$id = 0:(nrow(bv_layer@data) - 1)
    #assign(x=bvnom,value=bv_layer, envir=.GlobalEnv
    # todo CHARGER SHAPE EXPORTE CI DESSUS
    # jointure des donnes avec les donnes dans BaseEdaRiosRiversegmentsDamTurb@data r�cup�r� depuis main Rios result, premier truc lanc�
    # on commence par ne garder que les donn�es qui sont dans le shape
    bv_Rios <-
      object@data[object@data$id_drain %in% bv_layer@data$id_drain, ]
    # toutes les donn�es du shape ne sont pas dans le Rios, on supprime les quelques lignes
    bv_layer <- bv_layer[bv_layer@data$id_drain %in% bv_Rios$id_drain, ]
    
    # ci dessous j'ai essay� de renommer l'object avec les id_drain, c'est trop long !
    #			for (i in 1:length(bv_layer@lines)){
    #				cat(str_c(i,"\n"))
    #				bv_layer@lines[[i]]@ID<-as.character(bv_layer@data$id_drain[i])
    #			}
    stopifnot(nrow(bv_layer) == nrow(bv_Rios))
    
    
    # utilise mod_SpatialDataFrame pour faire la jointure
    bv_layer <- mod_SpatialDataFrame(
      SpPDF = bv_layer,
      data = bv_Rios,
      #  un dataframe
      by.spdf = "id_drain",
      # nom de la colonne contenant l'identifiant
      by.data = "id_drain"
    )   # nom de la colone contenant l'indentifiant de data
    
    
    # str(bv_layer@data)
    bv_layer[["taux_mortalite"]] <-
      1 - bv_layer[["survie_finale_par_segment"]]
    #mortalitetable<-as.data.frame(cbind(bv_layer[["id_drain"]],bv_layer[["pred"]],bv_layer[["nb_mort"]],bv_layer[["survie_finale_par_segment"]],bv_layer[["taux_mortalite"]]))
    #names(mortalitetable)<-c("id_drain","pred","nb_mort","survie","taux_mortalite")
    #write.table(mortalitetable, file = str_c(datawd,"/dataEDARios/mortalitetable_",bv,".csv"),sep=";",row.names=FALSE)
    nb_bassin <- sum(bv_layer[["pred"]], na.rm = TRUE)
    nb_aval_bassin <-
      sum(bv_layer[["pred"]][!bv_layer[["id_drain"]] %in% object@traveled_segments], na.rm =
            TRUE)
    bv_pate <-
      object@dataturb[object@dataturb$id_drain %in% bv_layer@data$id_drain, ]
    pate_layer <-
      readOGR(
        dsn = str_c(shpwd, "pate.shp"),
        layer = "pate",
        verbose = FALSE
      )
    pate_layer@data$order <- 1:nrow(pate_layer@data)
    #change 2013 pate_layer@data$bv[pate_layer@data$bv=='Gave de Pau-Oloron']<-"Adour"
    #change 2013 pate_layer@data$bv[pate_layer@data$bv=='AdourSaufPau']<-"Adour"
    pate_layer <-
      pate_layer[pate_layer@data$id_drain %in% bv_layer@data$id_drain, ]
    # certaines colonnes ne sont pas dans le pate layer
    # on va les chercher dans l'object
    sub <-
      object@dataturb[c(
        "id_roe",
        "mortalite",
        "mortalitefavorable",
        "mortalitedefavorable",
        "production_potentielle",
        "production_reelle",
        "nb_mort_potentiel",
        "nb_mort_reel"
      )]
    colnames(sub)[1] <- "ouv_id"
    
    pate_layer@data <-
      merge(
        pate_layer@data,
        sub,
        by = "ouv_id",
        all.x = TRUE,
        all.y = FALSE
      )
    pate_layer@data <- pate_layer@data[order(pate_layer@data$order), ]
    nbmort <- bv_layer[["nb_mort"]]
    ################################
    # Graphique pour un barrage
    #################################
    if (!is.null(id_roe)) {
      windows()
      plot(bv_layer, col = "grey40")
      # affiche les segments  � l'amont du barrage par appel de upstream_segments	(trait gros)
      if (!id_roe %in% pate_layer@data$ouv_id)
        stop ("Vous devriez choisir un barrage sur le bon bv")
      barrage_id_drain <-
        object@dataturb$id_drain[object@dataturb$id_roe == id_roe]
      requete <- new("RequeteODBC")# CHANGE 2013
      requete@baseODBC <- baseODBC
      requete@sql <-
        str_c('SELECT Rios.upstream_segments(', barrage_id_drain, ');')
      requete <- connect(requete)
      id_drain_amont <- requete@query$upstream_segments
      amont_layer <- bv_layer[bv_layer@data$id_drain %in% id_drain_amont, ]
      nb_ar_amont <- sum(amont_layer@data$pred, na.rm = TRUE)
      plot(amont_layer,
           col = "black",
           lwd = 1.5,
           add = TRUE)
      # affiche les densit�s sur le bassin
      mypalette = colorRampPalette(c("red", "yellow", "green"))
      quant = quantile(x = bv_layer[["pred"]], na.rm = TRUE)
      niveaux = cut(bv_layer[["pred"]], quant, right = FALSE, dig.lab = 1)
      niveaux <- as.factor(niveaux)# gsub("\\(","\\]",
      couleur = rev(mypalette(length(quant)))[match(niveaux, levels(as.factor(niveaux))) +
                                                1]    #pour avoir les couleurs vert, jaune, orange, rouge (2,3,4,5)
      plot(bv_layer[bv_layer[["pred"]] > 0, ],
           col = "black",
           lwd = 2.5,
           add = TRUE)
      plot(bv_layer,
           col = couleur,
           add = TRUE,
           lwd = 1.5)
      pourc <- round(nb_ar_amont / nb_bassin, 2)
      # affiche un nombre sur le plot au dessus du barrage et en aval du bassin
      #plot(pate_layer,add=TRUE,pch=16,cex=0.8)
      #plot(pate_layer,add=TRUE,pch=16,cex=0.5,col="yellow")
      #2 plots remplac�s par :
      plot(
        pate_layer,
        add = TRUE,
        pch = 21,
        cex = 0.8,
        bg = "grey",
        col = "black"
      )
      thedam_layer <- pate_layer[pate_layer@data$ouv_id %in% id_roe, ]
      plot(
        thedam_layer,
        col = "deepskyblue",
        pch = "*",
        cex = 3,
        add = TRUE
      )
      text(
        x = coordinates(thedam_layer)[1, 1],
        y = coordinates(thedam_layer)[1, 2],
        labels = str_c(round(nb_ar_amont), "(", pourc * 100, "%)"),
        col = "deepskyblue3",
        pos = 4,
        font = 2
      )
      title(paste(bv, id_roe, object@dataturb$nom[object@dataturb$id_roe ==
                                                    id_roe]))
      tronconaval <-
        bv_layer[which(bv_layer@data$distance_sea == min(bv_layer@data$distance_sea)), ]
      #bbox(tronconaval)
      text(
        x = mean(bbox(tronconaval)[1, ]),
        y = mean(bbox(tronconaval)[2, ]),
        label = round(nb_bassin)
      )  #nb ang. arrondi
      # la l�gende
      legend(
        x = legendlocation,
        title = titlelegend,
        legend =  gsub(",", "-", gsub("\\)", "\\[", levels(niveaux))),
        col = c(rev(mypalette(length(
          quant
        )))[2:5]),
        lty = 1,
        horiz = FALSE,
        bty = "n"
      )
      a <-
        dev.print(
          png,
          file = str_c(imgwd, "map_dam_", id_roe, espece, bv, ".png"),
          width = 400,
          height = 400
        )
      cat("-----------------------------------------------------------\n")
      cat(
        str_c(
          "Map for id ",
          thedam_layer@data$id_roe,
          "=",
          iconv(thedam_layer@data$nom, "UTF8"),
          "\n at ",
          round(as.numeric(thedam_layer@data$dmer)),
          " km from the sea \n"
        )
      )
      cat(str_c(
        "stock en aval du bassin versant (",
        bv,
        ")=",
        round(nb_bassin),
        " ",
        espece,
        "\n"
      ))
      cat(str_c(
        "stock en amont de l'ouvrage =",
        round(nb_ar_amont),
        " ",
        espece,
        "\n"
      ))
      cat(str_c("soit ", 100 * pourc, "% de la production totale estim�e \n"))
      cat("-----------------------------------------------------------\n")
    }
    ######################"
    # graphique des taux de mortalit�
    ######################
    
    if (sortie1) {
      windows()
      plot(bv_layer)
      mypalette = colorRampPalette(c("blue", "green", "yellow", "red"))
      quant = seq(from = 0, to = 1, by = 0.2)
      niveaux = cut(bv_layer[["taux_mortalite"]], quant, right = FALSE)
      couleur = mypalette(length(quant) - 1)[match(niveaux, levels(as.factor(niveaux)))]
      plot(bv_layer, col = couleur, add = TRUE)
      #pour n'afficher que les dams du bv correspondant
      plot(
        pate_layer,
        add = TRUE,
        pch = 21,
        cex = 1.2,
        bg = "grey",
        col = "black"
      )
      #title(iconv(paste("Mortalit�s cumul�es au niveau du bassin (en %) ",bv),"UTF8"))
      title(bv)
      mtext(str_c("Mortality bassin =", 100 * round(
        sum(bv_layer[["nb_mort"]], na.rm = TRUE) / sum(bv_layer[["pred"]], na.rm =
                                                         TRUE), 3
      ), "%"))
      legend(
        x = legendlocation,
        title = iconv("Mortality rate", "UTF8"),
        legend =  c("0=aval", gsub(",", "-", gsub(
          "\\)", "\\[", levels(niveaux)
        ))),
        col = c("black", mypalette(length(quant) - 1)),
        lty = 1,
        horiz = FALSE,
        bty = "n"
      )
      a <-
        dev.print(
          png,
          file = str_c(imgwd, "map_tx_mort_", espece, bv, ".png"),
          width = 400,
          height = 400
        )
    }
    ######################
    # graphique des nombre tu�s
    ######################
    if (sortie2) {
      windows()
      plot(bv_layer)
      mypalette = colorRampPalette(c("red", "yellow", "green", "blue"))
      nbmort <- bv_layer[["nb_mort"]]
      quant = quantile(nbmort[nbmort > 0], na.rm = TRUE)
      niveaux = cut(nbmort, quant, right = TRUE)
      oldlevel <- levels(niveaux)
      niveaux <- as.character(niveaux)
      niveaux[is.na(niveaux)] <- "NA"
      niveaux[nbmort == 0] <- 0
      
      
      bv_layer@data$class_mort <- niveaux
      couleur = c("grey", "midnightblue", rev(mypalette(length(quant) - 1)))
      if (0 %in% (levels(as.factor(niveaux)))) {
        datacouleur <-
          data.frame(couleur = couleur,
                     class_mort = c("NA", "0", oldlevel))
      } else {
        datacouleur <-
          data.frame(couleur = couleur[-2],
                     class_mort = c("NA", oldlevel))
      }
      bv_layer@data$num <- 1:nrow(bv_layer@data)
      bv_layer@data <- merge(bv_layer@data, datacouleur, by = "class_mort")
      bv_layer@data <-
        bv_layer@data[order(bv_layer@data$num), ]# reordering after merge
      #plot(bv_layer)
      plot(
        bv_layer,
        col = bv_layer@data$couleur,
        add = TRUE,
        lwd = 1
      )
      plot(
        bv_layer[nbmort > 0, ],
        col = bv_layer@data$couleur[nbmort > 0],
        add = TRUE,
        lwd = 2.5
      )
      plot(
        pate_layer,
        add = TRUE,
        pch = 21,
        cex = 1,
        bg = "grey",
        col = "black"
      )
      #title(iconv(paste("Mortalit�s cumul�es au niveau du bassin (en %) ",bv),"UTF8"))
      title(bv)
      mtext(str_c("Basin mortality = ", round(sum(
        bv_layer[["nb_mort"]], na.rm = TRUE
      )), " ", espece))
      
      legend(
        x = legendlocation,
        title = iconv("Segment mortality", "UTF8"),
        legend = datacouleur$class_mort,
        col = datacouleur$couleur,
        lty = 1,
        horiz = FALSE,
        bty = "n"
      )
      a <-
        dev.print(
          png,
          file = str_c(imgwd, "map_nb_mort_", espece, bv, ".png"),
          width = 400,
          height = 400
        )
    }
    
    ####################"
    # Sorties impression �cran
    #################
    
    
    cat(
      str_c(
        "Mean turbine mortality rates downstream on riversegments \n on the basin upstream from the first obstacle= ",
        round(mean(bv_layer[["taux_mortalite"]], na.rm = TRUE), 2),
        "\n"
      )
    )
    bv_layer[["taux_mortalite_all"]] <- bv_layer[["taux_mortalite"]]
    # on met z�ro aux NA on r�duite donc la mortalit� moyenne
    bv_layer[["taux_mortalite_all"]][is.na(bv_layer[["taux_mortalite_all"]])] <-
      0
    cat(
      str_c(
        "Mean mortality rate on all rivesegments \n sur l'ensemble du bassin = ",
        round(mean(bv_layer[["taux_mortalite_all"]], na.rm = TRUE), 2),
        "\n"
      )
    )
    cat(str_c(
      "Mean mortality in turbines on the basin = ",
      round(sum(nbmort, na.rm = TRUE)),
      " ",
      espece,
      "\n"
    ))
    cat(str_c(
      "Mean mortality rate when crossing hydropower plants=",
      round(mean(bv_pate$mortalite, na.rm = TRUE), 2),
      "\n"
    ))
    cat(str_c("Total production in the basin = ", round(sum(bv_layer[["pred"]], na.rm =
                                                              TRUE)), " ", espece, "\n"))
    cat(str_c(
      "Percentage of turine mortality on the basin = ",
      100 * round(sum(nbmort, na.rm = TRUE) / sum(bv_layer[["pred"]], na.rm =
                                                    TRUE), 3),
      "%",
      "\n"
    ))
    cat(str_c(
      "Number produced downstream from the first turbine = ",
      round(nb_aval_bassin),
      " ",
      espece,
      "\n"
    ))
    cat(str_c("which is ", round(
      100 * nb_aval_bassin / sum(bv_layer[["pred"]], na.rm = TRUE), 0
    ), "%", "\n"))
    
    cat("-----------------------------------------------------------\n")
    
    ####################"
    # Graphique ggplot des nb
    #################
    if (sortie3 | sortie4) {
      bb <<- bbox(bv_layer)
      location <- c(bb[1, 1], bb[2, 1], bb[1, 2], bb[2, 2])
      xscal <- scale_x_continuous("", breaks = NULL, limits = bb[1, ])
      yscal <- scale_y_continuous("", breaks = NULL, limits = bb[2, ])
      rangex <- bb[1, 2] - bb[1, 1]
      rangey <- bb[2, 2] - bb[2, 1]
      xlegend <- bb[1, 1] + loct[1] * rangex
      ylegend <- bb[2, 1] + loct[2] * rangey
      ylegendlow <- bb[2, 1] + (loct[2] - 0.25) * rangey
      scal <- list(xscal, yscal)
      stopifnot(all(bv_layer@data$order == 1:nrow(bv_layer@data)))
      bv_layer_fort <- fortify(bv_layer)
      bv_layer_fort <-
        merge(bv_layer_fort, bv_layer@data[, c("id", "pred", "taux_mortalite")])
      bv_layer_fortssna <- bv_layer_fort[!is.na(bv_layer_fort$pred), ]
      bv_layer_fort <- bv_layer_fort[order(bv_layer_fort$id), ]
      pate_layer_fort <- cbind(coordinates(pate_layer), pate_layer@data)
      colnames(pate_layer_fort)[1:2] <- c("long", "lat")
      pate_layer_fort$nb_mort_potentiel[is.na(pate_layer_fort$nb_mort_potentiel)] <-
        0
      pate_layer_fort$nb_mort_reel[is.na(pate_layer_fort$nb_mort_reel)] <-
        0
      pate_layer_fort <-
        pate_layer_fort[rev(order(
          pate_layer_fort$nb_mort_reel,
          pate_layer_fort$nb_mort_potentiel
        )), ]
      pate_layer_fort$num <- NA
      if (sum(pate_layer_fort$nb_mort_potentiel > 0) > 10) {
        pate_layer_fort$num[1:10] <- 1:10
        pate_layer_fort$num[pate_layer_fort$nb_mort_potentiel == 0] <- NA
      } else
        # dans ce cas le nb � �crire est aussi inf�rieur � 10
      {
        pate_layer_fort$num <- 1:length(pate_layer_fort$num)
        # puis on met NA au non >0
        pate_layer_fort$num[pate_layer_fort$nb_mort_potentiel == 0] <- NA
      }
      bv_layer_fort$taux_mortalite = 100 * bv_layer_fort$taux_mortalite
      pate_layer_fort$num2 <- 1:nrow(pate_layer_fort)
      pate_layer_fort$num2[!is.na(pate_layer_fort$nb_mort_potentiel) &
                             pate_layer_fort$nb_mort_potentiel == 0] <- NA
      pate_layer_fort$mortalite <- 100 * pate_layer_fort$mortalite
      kill <- round(sum(bv_layer[["nb_mort"]], na.rm = TRUE))
      kill <-
        str_c("Nb mort=",
              format(kill, big.mark = " "),
              "=",
              100 * round(sum(nbmort, na.rm = TRUE) / sum(bv_layer[["pred"]], na.rm =
                                                            TRUE), 3),
              "%")
      pate_layer_fort <<- pate_layer_fort
      bv_layer_fort <<- bv_layer_fort
      #xspan=location[3]-location[1]
      #yspan=location[4]-location[2]
    }
    if (sortie3) {
      # graphique des nb
      # il faut transformer le jeu de donn�es en jeu interpr�table par ggplot2
      # pour point je r�cup�re juste les latitudes et longitudes avec coordinates
      pdf(
        file = str_c(imgwd, "map_nb_mort_2_", espece, bv, ".pdf"),
        width = width,
        height = height
      )
      #png(file=str_c(imgwd,"map_nb_mort_2_",espece,bv,".png"),width=1000,height=1000,res=100) # il faut width/res=8 � 10
      
      # d�coupage
      if (is.null(mycut)) {
        mycut <- quantile(bv_layer_fortssna$pred, c(0, 0.2, 0.4, 0.6, 0.8, 1))
        bv_layer_fortssna$quant <- cut(bv_layer_fortssna$pred, mycut)
        levels(bv_layer_fortssna$quant) <-
          c("0-20", "20-40", "40-60", "60-80", "80-100")
        lev <- format(mycut, scientific = TRUE, digits = 2)
        nameslev <- c("percentiles", str_c(names(lev), "=", lev))
      } else {
        bv_layer_fortssna$quant <- cut(bv_layer_fortssna$pred, mycut)
        levels(bv_layer_fortssna$quant) <-
          str_c(mycut[1:(length(mycut) - 1)], "-",
                mycut[2:length(mycut)])
        nameslev <- ""
      }
      
      # recuperation de la carte
      if (!file.exists(str_c(ddatawd, "/fond", bv, ".Rdata"))) {
        fond <-
          get_map(
            location = rowMeans(bb),
            zoom = zoom,
            source = "google",
            maptype = 'satellite'
          )
        save(fond, file = str_c(ddatawd, "/fond", bv, ".Rdata"))
      } else
        load(file = str_c(ddatawd, "/fond", bv, ".Rdata"))
      g <- ggmap(fond)
      rect <-
        geom_rect(
          aes(
            xmin = bb[1, 1],
            xmax = bb[1, 2],
            ymin = bb[2, 1],
            ymax = bb[2, 2]
          ),
          fill = "black",
          alpha = 0.2
        ) #darken=c(0.5,"b")
      
      #			g1<-ggplot(data=pate_layer_fort,aes(x=num2,y=nb_mort_potentiel))+ geom_bar(stat="identity")+
      #					scale_color_brewer()+ theme_bw()+xlab("")+ylab("")
      if (nrow(pate_layer_fort[pate_layer_fort$nb_mort_potentiel == 0, ]) >
          0) {
        g <- g +	scal + rect +
          geom_path(
            aes(long, lat, group = group),
            col = "grey60",
            data = bv_layer_fort,
            lwd = 0.1,
            alpha = 1
          ) +
          geom_path(aes(long, lat, group = group, col = quant),
                    data = bv_layer_fortssna,
                    lwd = 0.2) +
          #scale_colour_gradientn(colours = rainbow(7))+
          scale_colour_brewer(name = expression(n[i]), palette = "YlOrRd") +
          geom_point(
            aes(long, lat, size = nb_mort_potentiel),
            data = pate_layer_fort[pate_layer_fort$nb_mort_potentiel == 0, ],
            col = "chartreuse",
            alpha = 0.7
          ) + # ,show.guide=FALSE does not work
          geom_point(
            aes(long, lat, size = nb_mort_potentiel),
            data = pate_layer_fort[pate_layer_fort$nb_mort_potentiel != 0, ],
            col = "skyblue",
            alpha = 0.7
          ) +
          geom_point(
            aes(long, lat, size = nb_mort_reel),
            data = pate_layer_fort[pate_layer_fort$nb_mort_potentiel != 0, ],
            col = "navy",
            alpha = 0.7
          ) +
          scale_size_continuous(name = expression(N["\u2021"] &
                                                    N["\u2020"]), range = c(3, 10)) +
          geom_text(
            aes(long, lat, label = num),
            col = "white",
            data = pate_layer_fort,
            size = 3,
            fontface = 2
          ) +
          annotate(
            "text",
            x = rep(xlegend, length(nameslev)),
            y = seq(
              from = ylegend,
              to = ylegendlow,
              length.out = length(nameslev)
            ),
            label = nameslev,
            col = "white",
            hjust = 0,
            size = 3
          ) +
          annotate(
            "text",
            x = bb[1, 1] + locsumnb[1] * rangex,
            y = bb[2, 1] + locsumnb[2] * rangey,
            label = kill,
            size = 3,
            col = "white"
          ) +
          theme(
            legend.key = element_rect(colour = NA, fill = 'grey20'),
            legend.position = locnb,
            legend.text = element_text(size = 10, colour = 'white'),
            legend.title = element_text(
              size = 10,
              face = "bold",
              hjust = 0,
              colour = 'white'
            ),
            legend.box = 'horizontal',
            legend.background = element_rect(colour = NA, fill = NA)
          )
        print(g)
        dev.off()
        
      } else {
        g <- g +	scal + rect +
          geom_path(
            aes(long, lat, group = group),
            col = "grey60",
            data = bv_layer_fort,
            lwd = 0.1,
            alpha = 1
          ) +
          geom_path(aes(long, lat, group = group, col = quant),
                    data = bv_layer_fortssna,
                    lwd = 0.2) +
          #scale_colour_gradientn(colours = rainbow(7))+
          scale_colour_brewer(name = expression(n[i]), palette = "YlOrRd") +
          #geom_point(aes(long,lat,size=nb_mort_potentiel),data=pate_layer_fort[pate_layer_fort$nb_mort_potentiel==0,],col="chartreuse",alpha=0.7)+ # ,show.guide=FALSE does not work
          geom_point(
            aes(long, lat, size = nb_mort_potentiel),
            data = pate_layer_fort[pate_layer_fort$nb_mort_potentiel != 0, ],
            col = "skyblue",
            alpha = 0.7
          ) +
          geom_point(
            aes(long, lat, size = nb_mort_reel),
            data = pate_layer_fort[pate_layer_fort$nb_mort_potentiel != 0, ],
            col = "navy",
            alpha = 0.7
          ) +
          scale_size_continuous(name = expression(N["\u2021"] &
                                                    N["\u2020"]), range = c(3, 10)) +
          geom_text(
            aes(long, lat, label = num),
            col = "white",
            data = pate_layer_fort,
            size = 3,
            fontface = 2
          ) +
          annotate(
            "text",
            x = rep(xlegend, length(nameslev)),
            y = seq(
              from = ylegend,
              to = ylegendlow,
              length.out = length(nameslev)
            ),
            label = nameslev,
            col = "white",
            hjust = 0,
            size = 3
          ) +
          annotate(
            "text",
            x = bb[1, 1] + locsumnb[1] * rangex,
            y = bb[2, 1] + locsumnb[2] * rangey,
            label = kill,
            size = 3,
            col = "white"
          ) +
          theme(
            legend.key = element_rect(colour = NA, fill = 'grey20'),
            legend.position = locnb,
            legend.text = element_text(size = 10, colour = 'white'),
            legend.title = element_text(
              size = 10,
              face = "bold",
              hjust = 0,
              colour = 'white'
            ),
            legend.box = 'horizontal',
            legend.background = element_rect(colour = NA, fill = NA)
          )
        print(g)
        dev.off()
      }
    }
    
    ####################"
    # Graphique ggplot des taux
    #################
    if (sortie4) {
      pdf(
        file = str_c(imgwd, "map_tx_mort_2_", espece, bv, ".pdf"),
        width = width,
        height = height
      )
      #ce<-readOGR(dsn=str_c(shpwd,"ce.shp"),layer="ce",verbose =FALSE)
      #ce_fort<-fortify(ce)
      #api_key<-"c7542bbfd6d64a05977489c38b739b2d"
      #fond2<-get_map(location=location,source = "osm", maptype = 'satellite',) #999 #1181 # 17016
      #g<-ggmap(fond2,darken=c(0.4,"darkblue"))
      if (!file.exists(str_c(ddatawd, "/fond2", bv, ".Rdata"))) {
        fond2 <-
          get_map(
            location = rowMeans(bb),
            zoom = zoom,
            source = "stamen",
            maptype = "toner"
          )
        save(fond2, file = str_c(ddatawd, "/fond2", bv, ".Rdata"))
      } else
        load(file = str_c(ddatawd, "/fond2", bv, ".Rdata"))
      theme_black <-
        function (base_size = 12,
                  base_family = "",
                  position = c(0.85, 0.6)) {
          theme_grey(base_size = base_size, base_family = base_family) %+replace%
            theme(
              axis.line = element_blank(),
              axis.text.x = element_text(
                size = base_size * 0.8,
                colour = 'white',
                lineheight = 0.9,
                vjust = 1
              ),
              axis.text.y = element_text(
                size = base_size * 0.8,
                colour = 'white',
                lineheight = 0.9,
                hjust = 1
              ),
              axis.ticks = element_line(colour = "white", size = 0.2),
              axis.title.x = element_text(
                size = base_size,
                colour = 'white',
                vjust = 1
              ),
              axis.title.y = element_text(
                size = base_size,
                colour = 'white',
                angle = 90,
                vjust = 0.5
              ),
              axis.ticks.length = unit(0.3, "lines"),
              
              legend.background = element_rect(colour = NA, fill = 'black'),
              legend.key = element_rect(colour = NA, fill = 'black'),
              legend.key.size = unit(1.2, "lines"),
              legend.key.height = NULL,
              legend.key.width = NULL,
              legend.text = element_text(size = base_size * 0.8, colour = 'white'),
              legend.title = element_text(
                size = base_size * 0.8,
                face = "bold",
                hjust = 0,
                colour = 'white'
              ),
              legend.position = position,
              legend.text.align = NULL,
              legend.title.align = NULL,
              legend.direction = "vertical",
              legend.box = NULL,
              
              panel.background = element_rect(fill = "black", colour = NA),
              panel.border = element_rect(fill = NA, colour = "white"),
              panel.grid.major = element_blank(),
              panel.grid.minor = element_blank(),
              panel.spacing = unit(0.25, "lines"),
              
              strip.background = element_rect(fill = "grey30", colour = "grey10"),
              strip.text.x = element_text(size = base_size * 0.8, colour = 'white'),
              strip.text.y = element_text(
                size = base_size * 0.8,
                colour = 'white',
                angle = -90
              ),
              
              plot.background = element_rect(colour = 'black', fill = 'black'),
              plot.title = element_text(size = base_size * 1.2, colour = "white"),
              plot.margin = unit(c(1, 1, 0.5, 0.5), "lines")
            )
        }
      rect <-
        geom_rect(
          aes(
            xmin = bb[1, 1],
            xmax = bb[1, 2],
            ymin = bb[2, 1],
            ymax = bb[2, 2]
          ),
          fill = "black",
          alpha = 0.2
        ) #darken=c(0.5,"b")
      if (guidetx == "horizontal") {
        monguide <-
          guides(
            size = guide_legend(
              direction = "horizontal",
              title.position = "top",
              label.position = "bottom",
              label.hjust = 0.5,
              label.vjust = 0.5
            ),
            colour = guide_colorbar(
              direction = "horizontal",
              barwidth = 10,
              title.position = "top",
              label.position = "bottom",
              label.hjust = 0.5,
              label.vjust = 0.5
            )
          )
      } else
        monguide <-
        guides(size = guide_legend(direction = "vertical"),
               barheight = 10)
      g <- ggmap(fond2, extent = 'panel', maprange = TRUE)
      g <- g +	scal + rect +
        geom_path(aes(long, lat, group = group, col = taux_mortalite), data =
                    bv_layer_fort) +
        scale_colour_gradientn(name = expression(tau[zeta]), colours = rich.colors(32)[5:32]) +
        #scale_colour_gradient2(name=iconv("Taux mortalit� cumul� \n � la d�valaison","UTF8"),low=muted("blue"),mid = "orange",high="red",midpoint = 50)+
        geom_point(
          aes(long, lat, size = mortalite),
          data = pate_layer_fort,
          col = "white",
          alpha = 0.8
        ) +
        scale_size_continuous(name = expression(bar(tau)), range = c(1.5, 6)) +
        scal + theme_black(position = loctx) +
        annotate(
          "text",
          col = coltx,
          x = bb[1, 1] + locsumtx[1] * rangex,
          y = bb[2, 1] + (locsumtx[2] + 0.03) * rangey,
          label = str_c("bar(tau[zeta])==",
                        100 * round(mean(
                          bv_layer[["taux_mortalite_all"]], na.rm = TRUE
                        ), 3)),
          size = 4,
          hjust = 0,
          parse = TRUE
        ) +
        annotate(
          "text",
          col = coltx,
          x = bb[1, 1] + locsumtx[1] * rangex,
          y = bb[2, 1] + (locsumtx[2] - 0.03) * rangey,
          label = str_c("bar(bar(tau))==",
                        100 * round(
                          mean(bv_pate$mortalite, na.rm = TRUE), 3
                        )),
          size = 4,
          hjust = 0,
          parse = TRUE
        ) +
        monguide + theme(legend.box = 'horizontal')
      
      print(g)
      dev.off()
      
      
      
    }
    list_sauv <-
      list(
        "mean_tau_zetta_up" = round(mean(bv_layer[["taux_mortalite"]], na.rm = TRUE), 3),
        "mean_tau_zetta" = round(mean(bv_layer[["taux_mortalite_all"]], na.rm =
                                        TRUE), 3),
        "Ndagger(sumnbmort)" = round(sum(nbmort, na.rm = TRUE)),
        "Ndagger" = round(sum(pate_layer@data$nb_mort_reel, na.rm = TRUE)),
        "Nddagger" = round(sum(
          pate_layer@data$nb_mort_potentiel, na.rm = TRUE
        )),
        "mean_tau" = round(mean(bv_pate$mortalite, na.rm = TRUE), 3),
        "N" = round(sum(bv_layer[["pred"]], na.rm = TRUE)),
        "T_dagger" = 100 * round(sum(nbmort, na.rm = TRUE) / sum(bv_layer[["pred"]], na.rm =
                                                                   TRUE), 3),
        "Ndown" = round(nb_aval_bassin)
      )
    
    save(list_sauv, file = str_c(ddatawd, "/list_sauv", espece, bv, ".Rdata"))
    bv_layer <<- bv_layer
    #			x11()
    #			df<-data.frame(x=1:10,y=1:10)
    #			g1<-ggplot(data=pate_layer_fort,aes(x=num2,y=nb_mort_potentiel))+ geom_bar(stat="identity")+
    #					scale_color_brewer()+ theme_bw()+xlab("")+ylab("")+theme_bw()
    #			g2<-ggplot(data=pate_layer_fort[1:10,],aes(x=num2,y=nb_mort_potentiel))+ geom_bar(stat="identity")+
    #					scale_color_brewer()+ theme_bw()+xlab("")+ylab("")+theme_bw()
    #			xscal<- scale_x_continuous("", breaks=NULL,limits=c(0,10))
    #			yscal<-scale_y_continuous("", breaks=NULL,limits=c(0,10))
    #			scal<-list(xscal, yscal)
    #			gg1<-ggplotGrob(g1)
    #			gg2<-ggplotGrob(g2)
    #			ggplot(df, aes(x = x, y = y)) +
    #					annotation_raster(test, xmin = 0, xmax = 8,
    #							ymin = 0, ymax = 10)+theme_bw()+scal+
    #					annotation_custom(gg1,xmin = 6, xmax = 10,
    #							ymin = 7, ymax = 10)+
    #					annotation_custom(gg2,xmin = 6, xmax = 10,
    #							ymin = 0, ymax = 5)
    
  }
)


#' this function applies mortality for each segment
#' the data.frame Riosmortalities is filled with segments upstream from dam, each column corresponds to a dam
#' object<-ba
#'
setMethod(
  "segment_mortality",
  signature = signature("BaseEdaRiosRiversegmentsDamTurb"),
  definition = function(object) {
    # create matrix
    # reduction aux id_drains presents en amont des barrages
    object@traveled_segments <- integer()
    for (i in 1:nrow(object@datadam)) {
      #
      svMisc::progress(
        value = i,
        max.value = nrow(object@datadam),
        progress.bar = TRUE
      )
      vect <- unlist(object@datadam[i, 1])
      if (length(vect) > 0)
        object@traveled_segments <- unique(c(object@traveled_segments, vect))
    }
    object@Riosmortalities <-
      as.data.frame(matrix(
        nrow = length(object@traveled_segments),
        ncol = nrow(object@datadam)
      ))
    colnames(object@Riosmortalities) <- object@dataturb$id_roe
    rownames(object@Riosmortalities) <-
      as.character(object@traveled_segments)
    for (i in 1:nrow(object@datadam)) {
      vect <-
        unlist(object@datadam[i, 1]) # donn�es correspondant au premier ouvrage et � la premi�re ligne de dataturb
      object@Riosmortalities[object@traveled_segments %in% vect, i] <-
        object@dataturb$mortalite[i]
    }
    object@Riosmortalities[is.na(object@Riosmortalities)] <-
      0 # mortalite de 0% si pas de turbine
    #write.table(object@Riosmortalities, file = str_c(datawd,"/dataEDARios/Riosmortalite.csv"),sep=";",row.names=FALSE)
    # calcul du produit cumule
    result <- cbind(as.numeric(rownames(object@Riosmortalities)),
                    apply(object@Riosmortalities, 1, function(X)
                      prod(1 - X)))
    colnames(result) <- c("id_drain", "survie_finale_par_segment")
    #write.table(result, file = str_c(datawd,"/dataEDARios/survie_finale_par_segment.csv"),sep=";",row.names=FALSE)
    # ci dessous pour ne pas avoir de survie_finale_par_segment.x...
    if ("survie_finale_par_segment" %in% colnames(object@data)) {
      object@data <-
        object@data[-match("survie_finale_par_segment", colnames(object@data))]
    }
    #			# si il reste � trainer des scories
    #			if ("mortalite_cumulee" %in% colnames(object@data)){
    #				object@data<-object@data[-match("mortalite_cumulee",colnames(object@data))]
    #			}
    object@data <-
      merge(object@data,
            result,
            by = "id_drain",
            all.x = TRUE,
            all.y = FALSE)
    mort <- 1 - object@data$survie_finale_par_segment
    mort[is.na(mort)] <- 0
    object@data$nb_mort <- mort * object@data$pred
    
    # From this calculation of the the mortality of each dam (in number)
    # On veut savoir le nombre de saumons produit en amont de chaque barrage
    # les donn�es sur les id_drains amont sont stock�s dans object@datadam
    progres <- winProgressBar(
      title = "Productions amont",
      label = paste("progression",
                    min = 0,
                    max = 1),
      initial = 0,
      width = 400
    )
    requete <- new("RequeteODBC")
    requete@open <- TRUE
    requete@baseODBC <- baseODBCdevalpomi
    #pour chaque ouvrage
    # id_drain = 231771
    z = 0
    zmax = length(object@dataturb$id_drain)
    
    
    for (id_drain in unique(object@dataturb$id_drain)) {
      #========================================
      
      indices = which(object@dataturb$id_drain == id_drain)
      ordre <-
        order(object@dataturb[indices, "dist_amont_drain"], decreasing = TRUE)
      indices <- indices[ordre]
      
      survies_cumulees_dans_drain <-
        1 # defaut pour avoir quelque chose � j = 1
      for (j in 1:length(indices)) {
        i = indices[j]
        id_roe <- object@dataturb$id_roe[i]
        
        survies_cumulees_dans_drain <-
          survies_cumulees_dans_drain * (1 - object@dataturb$mortalite[i])
        
        #recherche de la mortalit� cumul�e des ouvrages � l'aval
        
        
        requete@sql <-
          str_c(
            "select cast(unnest(regexp_split_to_array(ltree2text(chemin),E'\\\\.+')) as integer) from Rios.Riosvs2_loirebretagne where id_drain=",
            id_drain
          )
        requete <- connect(requete)
        parcours_aval <- requete@query[, 1]
        
        #parcours_aval<-parcours_aval[-length(parcours_aval)]# on ne veut pas du segment lui m�me ... ben si en fait !
        # le parcours aval comprends l'ouvrage lui m�me puisqu'on l'assigne aux tron�ons amont
        ouvrages_aval <-
          object@dataturb[object@dataturb$id_drain %in% parcours_aval &
                            object@dataturb$id_drain != id_drain, ]
        
        setWinProgressBar(progres,
                          z / zmax,
                          label = str_c(
                            "damcur :",
                            id_roe,
                            "(aval=",
                            str_c(ouvrages_aval$id_roe, collapse = "-"),
                            ")  n=",
                            z,
                            "/",
                            zmax
                          ))
        
        
        
        if (nrow(ouvrages_aval) > 0) {
          survieaval <- prod(1 - ouvrages_aval$mortalite)
        } else
          survieaval <- 1
        
        # on multiplie par la survie dans le drain, cette survie inclue l'ouvrage lui meme
        # car les segments amont ont appliqu� sa mortalite dans survie_finale_par_segment
        # et tous les ouvrages en aval de celui ci au sein du m�me drain
        
        #
        
        survieaval <- survieaval * survies_cumulees_dans_drain
        
        
        
        
        # Calcul pour le bassin versant situ� � l'amont de l'ouvrage --------------------
        
        indx_id_drains_amont <-
          object@data$id_drain %in% object@datadam[[i]]
        production <- object@data[indx_id_drains_amont, "pred"]
        #vecteur des survies en amont
        survie <-
          object@data$survie_finale_par_segment[indx_id_drains_amont]
        #vecteur des survies augment� des survies aval (0<survieaval<1 donc �a augmente)
        survieamont <- survie / survieaval
        object@dataturb[i, "production_potentielle"] <-
          sum(production, na.rm = TRUE)
        object@dataturb[i, "production_reelle"] <-
          sum(production * survieamont, na.rm = TRUE)
        # pour la boucle suivante
        
      }
      z = z + 1
    }
    #========================================
    odbcCloseAll()
    close(progres)
    
    object@dataturb$nb_mort_potentiel <-
      object@dataturb$mortalite * object@dataturb$production_potentielle
    object@dataturb$nb_mort_reel <-
      object@dataturb$mortalite * object@dataturb$production_reelle
    if (round(sum(object@data$nb_mort, na.rm = TRUE)) != round(sum(object@dataturb$nb_mort_reel, na.rm =
                                                                   TRUE)))
      print(
        str_c(
          "Attention : sum(object@data$nb_mort)=",
          round(sum(object@data$nb_mort, na.rm = TRUE)),
          " sum(object@dataturb$nb_mort_reel)=",
          round(sum(object@dataturb$nb_mort_reel, na.rm = TRUE))
        )
      )
    return(object)
  }
)

#' this function applies mortality for each segment
#' the data.frame Riosmortalities is filled with segments upstream from dam, each column corresponds to a dam
#' object<-BaseEdaRiosRiversegmentsDamTurb
#'






#' smolt_mortality_size This formula calculates the mortality for one size of salmon
#'
#' @param size A The fish size in meter : must be unique (not a vector) see smolt_mortality_all_size to use several size
#' @param Dr Diameter of the turbine in meter
#' @param nbblade Number of blades of the propeller
#' @param H Height of HPP in m
#' @param N Rotation speed in turns per minute
#' @param Q Maximum flow of the turbine in m3/s
#' @param typ Type of turbine one of "Kaplan","Francis","Pelton","Ichtyocompatible", Pelton mortality 100%, Icthyocompatible 0% mortality
#' @param formulek = type of formula to apply for Kaplan turbines "Larinier_Travade_2002" or "Bosc_Larinier_2000" , Default: 'Larinier_Travade_2002'
#' @param formulef = type of formulat to apply for Francis turbines "Larinier_Dartiguelongue_1989" or "Bosc_Larinier_2000", Default: 'Larinier_Dartiguelongue_1989'
#' @author C�dric Briand, Mathilde Labedan
#' @example
#' #' \dontrun{
#' if(interactive()){
#'smolt_mortality_size(Dr=2.4, nbblade=4, typ="Kaplan", H=3.75, n=140, Q=24,size=0.18, formulek = "Larinier_Travade_2002") # 10.11
#'smolt_mortality_size(Dr=2.4, nbblade=4, typ="Kaplan", H=3.75, n=140, Q=24,size=0.18, formulek = "Bosc_Larinier_2000") # 5.11
#'smolt_mortality_size(Dr=1.5, nbblade=9, typ="Francis", H=4.4, n=122, Q=5.5,size=0.18, formulef = "Larinier_Dartiguelongue_1989") # 17.5
#'smolt_mortality_size(Dr=1.5, nbblade=9, typ="Francis", H=4.4, n=122, Q=5.5,size=0.18, formulef = "Bosc_Larinier_2000") # 11.00
#' }
#' @rdname formule_smolts_size
#' @export
smolt_mortality_size <- function(size,
                                 Dr,
                                 nbblade,
                                 H,
                                 N,
                                 Q,
                                 typ = c("Kaplan", "Francis", "Pelton", "Ichtyocompatible"),
                                 formulek = "Larinier_Travade_2002",
                                 formulef = "Larinier_Dartiguelongue_1989")	{
  typ[is.na(typ)] <- "NA"
  if (!all(typ %in% c("Kaplan", "Francis", "Pelton", "Ichtyocompatible")))
    warning(
      sprintf(
        "typ %s not processed, should be one of Kaplan, Francis, Pelton, Ichtyocompatible",
        unique(typ[!typ %in% c("Kaplan", "Francis", "Pelton", "Ichtyocompatible")])
      )
    )
  M <- vector()
  indexk <- typ == "Kaplan" & !is.na(Dr) & !is.na(nbblade)
  indexf <- typ == "Francis" & !is.na(H) & !is.na(Dr) & !is.na(N)
  indexp <- typ == "Pelton" & !is.na(typ)
  indexi <- typ == "Ichtyocompatible" & !is.na(typ)
  if (length(size) != 1)
    stop ("Size argument must be length one")
  # nothing is done for other
  # Formule Saumon Kaplan
  if (formulek == "Larinier_Travade_2002") {
    # size in cm
    # pi/180 converts angle in radians
    # The calculation if done at mid blade (see Larinier and Travade 2002, Briand et al., 2015)
    M[indexk] = pmin(100,
                     100 * sin(pmin(90,
                                    pi / 180 * (
                                      13.41 + 42.8 * (size * nbblade[indexk]) /
                                        (pi * (Dr[indexk] + Dr[indexk] * (
                                          0.055 * nbblade[indexk] + 0.177
                                        )) / 2)
                                    ))) ^ 2) # pmin
  } else if (formulek == "Bosc_Larinier_2000") {
    M[indexk] =
      pmin(100,-13.85 + 45.38 * (size / Dr[indexk] * H[indexk] ^ 0.5) ^ 1.442 + 6.953 * nbblade[indexk] ^
             0.608)
  }
  
  diamfrancis <- Dr[indexf]
  if (formulef == "Larinier_Dartiguelongue_1989") {
    # The calculation if done at mid blade (see Larinier and Dartiguelongue 1989,Briand et al., 2015)
    Dr0.5 <- vector()
    Dr0.5[indexf] = Dr[indexf] - Q[indexf] / (7.82 * Dr[indexf] * sqrt(H[indexf]))
    Dr0.5francis <- Dr0.5[indexf]
    Dr0.5[indexf] <- pmax(Dr[indexf] / 2, Dr0.5[indexf])
    Dr0.5franciscor <- Dr0.5[indexf]
    francis_Dr_list <<- list(Drfrancis, Dr0.5francis, Dr0.5franciscor)
    if (sum(is.na(Q[indexf])) > 0)
      cat("Attention you loose data by calculating mi-aube diameter (missing Q)")
    M[indexf] =
      100 * sin((pi / 180) * pmin(90, 6.54 + 0.218 * H[indexf] + 118 * size -
                                    3.88 * Dr0.5[indexf] + 0.0078 * N[indexf])) ^ 2
  } else if (formulef == "Bosc_Larinier_2000") {
    M[indexf] =
      100 * sin((pi / 180) * pmin(90, -17.98 + 45.62 *  H[indexf] ^ 0.181 * Dr[indexf] ^
                                    -0.207 * size ^ 0.224)) ^ 2
  }
  M[indexp] = 100
  M[indexi] = 0
  return(M)
}



#'  smolt mortalities for a matrix of size class and abundance, Applies the smolt_mortality_size to a matrix of size
#'
#' This function takes the matrix of size class and the matrix of size number (these can vary from one turbine to the next)
#' and return either a vector of the average mortality (weighted by proportion of the different size) or
#' the matrix of mortality to get the detail of mortality per size
#' @param size_table A table containing the proportion of size per turbine (the sum of row must be one)
#' @param middle_class A table containing the "average" size to which the proportion applies, this
#' can be the center of the class or the average value of the class center derived from the population structure if available
#' @param return_type One of vector or matrix, if matrix the class will return a list with the mortality per size class
#' otherwise it will return,  Default: c("vector", "matrix")
#' @param ... Other parameters passed to the smolt_mortality_size function EXCEPT the size
#' @return Either a matrix with size in column and turbine in line or a vector of mortalities per turbine
#' @author C�dric Briand, Mathilde Labedan
#' #' @examples
#' \dontrun{
#' if(interactive()){
#smolt_mortality_allsize(
#		size_table=data.frame(
#				"0.15"=rep(1/2,3),
#				"0.18"=rep(1/2,3))	,
#		middle_class = c(0.15,0.18)	,
#		Dr = c(2.4,1.5,2),
#		nbblade = c(4,10,4),
#		H = c(3.75,4.4,100),
#		N = c(140,122,1000),
#		Q = c(24,5.5,20),
#		typ = c("Kaplan","Francis","Pelton"),
#		formulek = "Bosc_Larinier_2000",
#		formulef = "Bosc_Larinier_2000",
#		return_type="vector")
##[,1]       [,2]
##[1,]   4.461673   5.111119
##[2,]   9.42        11
##[3,]  100          100
#'  }
#' }
#' @rdname smolt_mortality_allsize
#' @export
smolt_mortality_allsize <-
  function(size_table,
           middle_class,
           return_type = "vector",
           ...) {
    if (length(return_type) > 1)
      stop("Return type choose one value, vector or matrix")
    if (!return_type %in% c("vector", "matrix"))
      stop("return_type should be one of vector or matrix")
    if (ncol(size_table) != length(middle_class))
      stop("the number of column of size_table and the length of middle_class have to match")
    mortality_table <-
      mapply(smolt_mortality_size,
             size = middle_class,
             MoreArgs = list(...))
    if (return_type == "vector") {
      return(as.numeric(round(
        rowSums(mortality_table * size_table), 2
      )))
    } else {
      return(round(mortality_table, 2))
    }
  }


#========================================
#=========================================
# Mortalit� anguille par type de turbine
#========================================
#=========================================
# Il faut recalculer les formules pour les Francis et les Kaplan avec les nouvelles valeurs de d�bits




#TODO comment the function for eel

#' Calculation of turbines mortality for eel for Kaplan and Francis turbines.
#' For Kaplan Gomes et Larinier, 2008 propose three formulas given mortality percentage (M) according to eel size
#'  size (TL in m), wheel diameter Dr (in m), nominal flow Q (in m3/s) and turbine rotation speed N (in trn/min) :
#'  M1 : M (%) = 4.67 TL^1.53 Dr^-0.48 N^0.6
#'  M2 : M (%) = 6.59 TL^1.63 Q^-0.24 N^0.63
#'  M3 : M (%) = 12.42 TL^1.36 Q^-0.22 Dr^-0.10 N^0.49
#' For Francis, we use the formula developped for salmon by Bosc and Larinier (2000)
#'  M4 : M(%) =  100*sin((pi/180)*pmin(90,-17.98 + 45.62 *  H^0.181 * Q^-0.207 * TL^0.224))^2
#' @param Size The fish size in meter : must be unique (not a vector) see smolt_mortality_all_size to use several size
#' @param Dr Diameter of the wheel, in m
#' @param Q Flow in the turbine in m3 per second
#' @param N Rotation speed in turn per minute
#' @param H height of dam in m
#' @param QND A vector describing whether Q N and D are avalaible. Given data availabilities, different formulas are used
#' see Gomez and Larinier, 2008
#' @param typ PARAM_DESCRIPTION, Default: c("Kaplan", "Francis", "Pelton", "Ichtyocompatible")
#' @return A vector of mortalities
#' @examples
#' \dontrun{
#' if(interactive()){
#eel_mortality_size(Dr=1.78,Q=8,N=117,H=3,QND="QND",size=0.70, typ="Francis") #21.49
#eel_mortality_size(Dr=1.3,Q=5.2,N=205,H=3,QND="QND",size=0.70, typ="Kaplan") #70.35
#'  }
#' }
#' @rdname eel_mortality_size
#' @export
eel_mortality_size <- function(Dr,
                               Q,
                               N,
                               H,
                               QND,
                               size,
                               typ = c("Kaplan", "Francis", "Pelton", "Ichtyocompatible"))
{
  # --- initial tests -----------------------------------------
  typ[is.na(typ)] <- "NA"
  if (!all(typ %in% c("Kaplan", "Francis", "Pelton", "Ichtyocompatible")))
    warning(
      sprintf(
        "typ %s not processed, should be one of 'Kaplan', 'Francis', 'Pelton', 'Ichtyocompatible'",
        unique(typ[!typ %in% c("Kaplan", "Francis", "Pelton", "Ichtyocompatible")])
      )
    )
  QND[is.na(QND)] <- "NA"
  if (!all(QND %in% c("QND", "QN", "ND")))
    warning(sprintf(
      "QND %s not processed, should be one of 'QND','QN','ND'",
      unique(QND[!QND %in% c("QND", "QN", "ND")])
    ))
  if (size > 1)
    warning("Size >1 : size should be provided in meter")
  # --- Check types -----------------------------------------
  M <- rep(NA, length(typ))
  indexk <- typ == "Kaplan" & !is.na(typ)
  indexf <- typ == "Francis" & !is.na(typ)
  indexp <- typ == "Pelton" & !is.na(typ)
  indexi <- typ == "Ichtyocompatible" & !is.na(typ)
  
  # --- Kaplan ------------------------------------------------
  idxQND = QND == "QND"
  idxQN = QND == "QN"
  idxND = QND == "ND"
  if (sum(indexk & idxQND) > 0)
    M[indexk &
        idxQND] <-
    pmin(100, 12.42 * size ^ 1.36 * Q[indexk &
                                        idxQND] ^ -0.22 * Dr[indexk & idxQND] ^ -0.10 * N[indexk &
                                                                                            idxQND] ^ 0.49)
  if (sum(indexk & idxQN) > 0)
    M[indexk &
        idxQN] <-
    pmin(100, 6.59 * size ^ 1.63 * Q[indexk &
                                       idxQN] ^ -0.24 * N[indexk & idxQN] ^ 0.63)
  if (sum(indexk & idxND) > 0)
    M[indexk &
        idxND] <-
    pmin(100, 4.67 * size ^ 1.53 * Dr[indexk &
                                        idxND] ^ -0.48 * N[indexk & idxND] ^ 0.6)
  # ---  Francis -----------------------------------------------
  if (sum(indexf) > 0)
    M[indexf] =
    100 * sin((pi / 180) * pmin(90, -17.98 + 45.62 *  H[indexf] ^ 0.181 * Dr[indexf] ^
                                  -0.207 * size ^ 0.224)) ^ 2
  # --- Pelton --------------------------------------------------
  if (sum(indexp) > 0)
    M[indexp] = 100
  # --- ichtyocompatible ----------------------------------------
  if (sum(indexi) > 0)
    M[indexi] = 0
  return(M)
}


#'  eel mortalities for a matrix of size class and abundance, Applies the eel_mortality_size to a matrix of size
#'
#' This function takes the matrix of size class and the matrix of size number (these can vary from one turbine to the next)
#' and return either a vector of the average mortality (weighted by proportion of the different size) or
#' the matrix of mortality to get the detail of mortality per size
#' @param size_table A table containing the proportion of size per turbine (the sum of row must be one)
#' @param middle_class A table containing the "average" size to which the proportion applies, this
#' can be the center of the class or the average value of the class center derived from the population structure if available
#' @param return_type One of vector or matrix, if matrix the class will return a list with the mortality per size class
#' otherwise it will return,  Default: c("vector", "matrix")
#' @param ... Other parameters passed to the smolt_mortality_size function EXCEPT the size
#' @return Either a matrix with size in column and turbine in line or a vector of mortalities per turbine
#' @author C�dric Briand, Mathilde Labedan
#' #' @examples
#' \dontrun{
#' if(interactive()){
#eel_mortality_allsize(
#		size_table=data.frame(
#				"s0.50"=rep(1/3,3),
#				"s0.70"=rep(1/3,3),
#				"s0.90"=rep(1/3,3))	,
#		middle_class = c(0.5,0.7,0.9)	,
#		Dr = c(1.78,1.3,1.5,0,1.5),
#		H = c(3,   3,   4.4,0,5.2),
#		N = c(117,205,122,0,223),
#		Q = c(8,5.2,5.5,0,12),
#		QND=c(NA,"QND",NA,NA,"QND"),
#		typ = c("Francis","Kaplan","Francis","Pelton","Kaplan"),
#		return_type="matrix")
#[,1]      [,2]      [,3]
#[1,]  16.94863  21.49516  25.39744
#[2,]  44.52102  70.35569  99.02292
#[3,]  23.47612  29.11836  33.86979
#[4,] 100.00000 100.00000 100.00000
#[5,]  38.05057  60.13057  84.63145
#'  }
#' }
#' @rdname eel_mortality_allsize
#' @export
eel_mortality_allsize <-
  function(size_table,
           middle_class,
           return_type = "vector",
           ...) {
    if (length(return_type) > 1)
      stop("Return type choose one value, vector or matrix")
    if (!return_type %in% c("vector", "matrix"))
      stop("return_type should be one of vector or matrix")
    if (ncol(size_table) != length(middle_class))
      stop("the number of column of size_table and the length of middle_class have to match")
    # apply the smolt mortality size to each size class center
    mortality_table <-
      mapply(eel_mortality_size,
             size = middle_class,
             MoreArgs = list(...))
    if (return_type == "vector") {
      return(round(rowSums(mortality_table * size_table), 2))
    } else {
      return(round(mortality_table, 2))
    }
  }


#' calculMortaliteOuvrage2 saumon
#' @description renvoit la matrice des mortalites avec une ligne par ouvrage et 3 colonnes, meilleure, mediane, pire
#' @aliases calculMortaliteOuvrage
#' @usage calculMortaliteOuvrage(Qmodule,Qequipement,alphai=c(1.5,2.7,3.8,4.8,6.4),	delta=cbind(c(-2.4,8.7877),c(-2.400580,5.767987),c(-4.558, 7)),tau=c(0.13,0.35,0.65))
#' @param Qmodule valeur ou vecteur de modules (un par ouvrage) see \link{\code{calculRatioDebits}}
#' @param Qequipement valeur ou vecteur de d�bits d'�quipements (un par ouvrage) see \link{\code{calculRatioDebits}}
#' @param alphai vecteurs des rapports entre Qmodule et Q75, Q90, Q95, Q97.5 et Q99
#' @param delta: matrices des coefficients des r�gressions logistiques par ouvrage- 1�re colonne situation meilleure, 2�me colonne situation mediane et 3�me colonne situation pire
#' @param tau: vecteurs des mortalit�s turbines (basse, moyenne mediane)
#' @return a matrix with mortalities of eel at each dam
#' @author Hilaire Drouineau, Patrick Lambert, Celine Jouanin
#' @export
calculMortaliteOuvrage = function(Qmodule,
                                  Qequipement,
                                  alphai = c(1.5, 2.7, 3.8, 4.8, 6.4),
                                  tau = c(0.13, 0.35, 0.65)) {
  if (length(alphai) == 5) {
    debitsClasses = Qmodule %o% alphai #une matrice avec une ligne par ouvrage et en colonne les diff�rents d�bits class�s
  } else{
    debitsClasses = cbind(
      Qmodule * alphai[, 1],
      Qmodule * alphai[, 2],
      Qmodule * alphai[, 3],
      Qmodule * alphai[, 4],
      Qmodule * alphai[, 5]
    )
  }
  ratioDebits = calculRatioDebits(debitsClasses, Qequipement, Qmodule)
  propTurb = propPassageTurbine2(ratioDebits) #proportion passant dans les turbines selon les 3 sc�narios
  if (length(tau) == 3) {
    return(matrix(rep(tau, length(Qmodule)), length(Qmodule), length(tau), byrow =
                    TRUE)  * propTurb)
  } else{
    return(tau  * propTurb)
  }
}
#calculMortaliteOuvrage(c(100,200,122),c(20,30,2000))
