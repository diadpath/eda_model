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
#' @slot basin="character" If chosen the class will narrow down to this basin
#' @slot datadam="data.frame" The data from the dam : inherited from BaseEdaRiosRiversegmentsDam
#' @slot dam_rn_dwn Table joining each dam with the dam downstream : inherited from BaseEdaRiosRiversegmentsDam
#' @slot tablemortalitydam After the calculation, the table containing mortalities estimated per dam
#' @slot tablemortalityturbine After the calculation, the table containing mortalities estimated per turbine
#' @slot tablehppdbeel Source data from the dbeel before calculation
#' @slot tableturbinedbeel Source data from the dbeel before calculation
#' @slot tablemortalityturbine After the calculation, the table containing mortalities estimated per turbine
#' @slot schema_devalpomi Schema to load the hydro segment quantile table 
#' @slot table_hydro_segment_quantile Table to load the hydro segment quantile table
#' @slot year Year is comprised between ob_starting_date and ob_ending_date, all other records are removed


setClass(
  Class = "BaseEdaRiosRiversegmentsDamTurb",
  representation = representation(
    tablemortalitydam = "data.frame",
    tablemortalityturbine = "data.frame",
    tablehppdbeel = "data.frame",
    tableturbinedbeel = "data.frame",
    tableflow = "data.frame",
    schema_devalpomi = "character",
    table_hydro_segment_quantile = "character",
    year = "integer"
  ),
  prototype = prototype(),
  contains = "BaseEdaRiosRiversegmentsDam"
)

# INITIALIZE METHOD -------------------------------------

setMethod("initialize", "BaseEdaRiosRiversegmentsDamTurb",
          function(.Object,
                   jointable,
                   joinschema,
                   join_obstruction_rn_downstream,
                   ...) {
            
            .Object <-
              callNextMethod(
                .Object,
                jointable = jointable,
                joinschema = joinschema,
                join_obstruction_rn_downstream = join_obstruction_rn_downstream,
                ...
              )  # ... passes other arguments to BaseEdaRios Initialize method
            if (is.null(.Object@year))  cat("Note : year is NULL in class arguments, you risk to have duplicated values corresponding to multiple periods, this is not advised for BaseEdaRiosRiversegmentsDamTurb")
            .Object
          })
#showMethods("initialize")

# LOADB METHOD -------------------------------------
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
    
    cat("Calling loaddb2 method from parent class, this will load all data in sudoang \n")
    object <- loaddb2(object) # calls the loaddb2 from parent class
    con <- DBI::dbConnect(
      drv = RPostgres::Postgres(),
      host = getOption("eda.host"),
      dbname = getOption("eda.dbname"),
      port = getOption("eda.port"),
      user = getOption("eda.user"),
      password = getOption("eda.password")
    )
    
    if (is.null(object@year))  cat("Note : year is NULL in class arguments, you risk to have duplicated values corresponding to multiple periods, this is not advised for BaseEdaRiosRiversegmentsDamTurb")
    
    # loading predictions silver and smolt -----------------------------------
    # adding predictions there so as not to mess up with dataload method in EDA_build
    # View rn_rna_rne_rns only takes latest assessment year (there are more than one row
    # per idsgegment in the rns table....)
    mainquery <- "
          SELECT
          idsegment,
          neel,
          nsilver,
          psilver150300,
          psilver300450,
          psilver450600,
          psilver600750,
          psilver750,
          pmale150300,
          pmale300450,
          pmale450600,
          pfemale300450,
          pfemale450600,
          pfemale600750,
          pfemale750,
          pmale,
          prod_mod_hist,
          prod_mod_actu,
          prod_obs
          FROM
          dbeel_rivers.rn_rna_rne_rns
          "
    mainquery <- gsub("\\n", " ",	mainquery)
    mainquery <- gsub("\\t", "",	mainquery)
    if (any(object@zonegeo != 'all')) {
      level_key <- c("France" = "FR",
                     "Spain" = "SP",
                     "Portugal" = "PT")
      zone <- dplyr::recode(object@zonegeo,!!!level_key)
      where <-             glue::glue_sql(" WHERE country in ({zone*})", .con = con)
      
    } else if (object@zonegeo == 'all') {
      where <- " WHERE TRUE"
    }
    
    
    if (!length(object@emu) == 0){
      emu <- object@emu
      andemu <- glue::glue_sql(" AND emu in ({emu*})", .con = con)
    } else {
      andemu <- ""
    }
    if (!length(object@basin)==0){
      basin <- object@basin
      andbasin <- glue::glue_sql(" AND basin in ({basin*})", .con = con)
    } else {
      andbasin <- ""
    }
    
    #anddate <- "AND date = '2026'" # latest run of rns predictions
    
    query <- paste0(mainquery, where, andemu, andbasin, ";") 
    
    t0 <- Sys.time()
    predictions <- dbGetQuery(con, query)
    object@data <-
      inner_join(object@data, predictions, by = "idsegment")
    
    cat(paste(
      "time for query on additional predictions (secs) =",
      round(difftime(Sys.time(), t0, units = "secs"), 2),
      " \n"
    ))
    cat(paste("object@data updated:", nrow(predictions), "lines\n"))
    
    # loading the data for hpp ------------------------------------
    
    # note id comes from view_dbeel_hpp
    mainquery <-
      glue::glue_sql("SELECT 
                  id, 
                  view_dbeel_hpp.op_id,
                  op_gis_systemname,
                  op_gis_layername,
                  op_gislocation,
                  op_placename,  
                  op_op_id,    
                  id_original,
                  rn_rna.country,
                  ob_id,
                  ob_no_origin,
                  ob_no_type,
                  ob_no_period,
                  ob_starting_date,
                  ob_ending_date,
                  data_provider.dp_name,
                  ot_no_obstruction_type,
                  ot_obstruction_number,
                  ot_no_mortality_type,
                  ot_no_mortality,
                  po_no_obstruction_passability,
                  po_obstruction_height,
                  po_downs_pb,
                  po_downs_water_depth,                 
                  date_last_update,
                  author_last_update,
                  comment_update,
                  mitigation_measure_no_id,
                  hpp_id,
                  hpp_name,
                  hpp_main_grid_or_production,
                  hpp_presence_bypass,
                  hpp_total_flow_bypass,
                  hpp_orient_flow_no_id,
                  hpp_presence_of_bar_rack,
                  hpp_bar_rack_space,
                  hpp_surface_bar_rack,
                  hpp_inclination_bar_rack,
                  hpp_presence_bypass_trashrack,
                  hpp_nb_trashrack_bypass,
                  hpp_turb_max_flow,
                  hpp_reserved_flow,
                  hpp_flow_trashrack_bypass,
                  hpp_max_power,
                  hpp_orientation_bar_rack,
                  hpp_id_original,
                  hpp_source,
                  (('http://maps.google.fr/maps?q='::text || st_y(st_transform(the_geom, 4326))) || ','::text) || st_x(st_transform(the_geom, 4326)) AS googlemapscoods
                  FROM ",object@joinschema,".view_dbeel_hpp 
                  JOIN dbeel.data_provider ON view_dbeel_hpp.ob_dp_id = data_provider.dp_id",
                     " JOIN ", object@joinschema, ".", "join_obstruction_rn jo ON jo.op_id = view_dbeel_hpp.op_id",
                     " JOIN ", object@schema, ".", "rn_rna ON jo.idsegment = rn_rna.idsegment", .con = con)
    mainquery <- gsub("\\n", " ",	mainquery)
    mainquery <- gsub("\\t", "",	mainquery)
    if (any(object@zonegeo != 'all')) {
      level_key <- c("France" = "FR",
                     "Spain" = "SP",
                     "Portugal" = "PT")
      zone <- dplyr::recode(object@zonegeo,!!!level_key)
      where <-             glue::glue_sql(" WHERE rn_rna.country in ({zone*})", .con = con)
      
    } else if (object@zonegeo == 'all') {
      where <- " WHERE TRUE"
    }
    
    # default and clause for year
    if (!length(object@year) == 0) {
      year <- object@year
      andyear <-  glue::glue_sql("AND {year}>= extract(YEAR FROM ob_starting_date) AND {year} <  extract(YEAR FROM ob_ending_date)", .con = con)
      cat(sprintf("Note : in obstruction the periods corresponding to year %s are selected \n", year))
    } else {
      andyear <- ""
    }
    
    if (!length(object@emu) == 0) {
      emu <- object@emu
      andemu <- glue::glue_sql(" AND emu in ({emu*})", .con = con)
    } else {
      andemu <- ""
    }
    if (!length(object@basin) == 0) {
      basin <- object@basin
      andbasin <- glue::glue_sql(" AND basin in ({basin*})", .con = con)
    } else {
      andbasin <- ""
    }
    
    query <- paste0(mainquery, where, andyear, andemu, andbasin, ";") 
    
    t1 <- Sys.time()
    object@tablehppdbeel <- dbGetQuery(con, query)
    # note duplicated op_id are expected in the latest version, same dam at different period
    # but these must be ob_id
    if (any(duplicated(object@tablehppdbeel$ob_id)))
      warnings(
        sprintf("there are duplicated ob_id in object@tablehppdbeel: %s.%s joined with %s.%s",
                object@joinschema,"view_dbeel_hpp",
                object@joinschema, "join_obstruction_rn")
      )
    cat(paste("time for query on hpp (secs) =", round(
      difftime(Sys.time(), t1, units = "secs"), 2
    ), " \n"))
    cat(paste("hpp data loaded:", nrow(object@tablehppdbeel), "lines\n"))
    
    # loading the data for turbines ------------------------------------
    
    mainquery <-          
      glue::glue_sql(
        "SELECT dbeel_turbine.* FROM ",object@joinschema,".dbeel_turbine",
        " JOIN ", object@joinschema,".view_dbeel_hpp ON dbeel_turbine.turb_hpp_id = hpp_id",
        " JOIN ", object@joinschema, ".", "join_obstruction_rn jo ON jo.op_id = view_dbeel_hpp.op_id",
        " JOIN ", object@schema, ".", "rn_rna ON jo.idsegment = rn_rna.idsegment", .con = con)
    
    if (any(object@zonegeo != 'all')) {
      level_key <- c("France" = "FR",
                     "Spain" = "SP",
                     "Portugal" = "PT")
      zone <- dplyr::recode(object@zonegeo,!!!level_key)
      where <-             glue::glue_sql(" WHERE rn_rna.country in ({zone*})",
                                          .con = con)
      
    } else if (object@zonegeo == 'all') {
      where <- " WHERE TRUE"
    }
    
    # default and clause for year
    if (!length(object@year) == 0) {
      year <- object@year
      andyear <-  glue::glue_sql("AND {year}>= extract(YEAR FROM ob_starting_date) AND {year} <  extract(YEAR FROM ob_ending_date)", 
                                 .con = con)
    } else {
      andyear <- ""
    }
    
    if (!length(object@emu) == 0) {
      emu <- object@emu
      andemu <- glue::glue_sql(" AND emu in ({emu*})", 
                               .con = con)
    } else {
      andemu <- ""
    }
    if (!length(object@basin) ==0) {
      basin <- object@basin
      andbasin <- glue::glue_sql(" AND basin in ({basin*})", 
                                 .con = con)
    } else {
      andbasin <- ""
    }
    
    query <- paste0(mainquery, where, andyear, andemu, andbasin, ";") 
    
    
    t2 <- Sys.time()
    object@tableturbinedbeel <-  dbGetQuery(con, query)
    cat(paste(
      "turbine data loaded:",
      nrow(object@tableturbinedbeel),
      "lines\n"
    ))
    cat(paste("time for query on turbines (secs) =", round(
      difftime(Sys.time(), t2, units = "secs"), 2
    ), " \n"))
    
    # loading silver eel data ---------------------------------------------------------------------------
    
    mainquery <- glue::glue_sql(
      "SELECT rn_rna_cumul_silver.idsegment, 
              cnfemale300450,
              cnfemale450600,
              cnfemale600750,
              cnfemale750,
              cnmale150300,
              cnmale300450,
              cnmale450600,
              cnsilver150300,
              cnsilver300450,
              cnsilver450600,
              cnsilver600750,
              cnsilver750,
              cnsilver
              FROM dbeel_rivers.rn_rna_cumul_silver",
      " JOIN ", object@schema, ".", "rn_rna ON rn_rna_cumul_silver.idsegment = rn_rna.idsegment",
      .con = con
    )
    mainquery <- gsub("\\n", " ",	mainquery)
    mainquery <- gsub("\\t", "",	mainquery)
    if (any(object@zonegeo != 'all')) {
      level_key <- c("France" = "FR",
                     "Spain" = "SP",
                     "Portugal" = "PT")
      zone <- dplyr::recode(object@zonegeo,!!!level_key)
      where <-             glue::glue_sql(" WHERE rn_rna.country in ({zone*})", .con = con)
      
    } else if (object@zonegeo == 'all') {
      where <- " WHERE TRUE"
    }
    
    
    if (!length(object@emu) == 0) {
      emu <- object@emu
      andemu <- glue::glue_sql(" AND emu in ({emu*})", .con = con)
    } else {
      andemu <- ""
    }
    if (!length(object@basin) == 0) {
      basin <- object@basin
      andbasin <- glue::glue_sql(" AND basin in ({basin*})", .con = con)
    } else {
      andbasin <- ""
    }
    
    # loading all and running a merge after is way way faster than using a where idsegment in clause
    #  as the idsegment was not indexed.
    t3 <- Sys.time()
    requete <- paste0(mainquery, where, andemu, andbasin, ";") 
    upstream_productions <- dbGetQuery(con, requete)
    cat(paste(
      "upstream_productions_loaded:",
      nrow(upstream_productions),
      "lines\n"
    ))
    cat(paste(
      "time for query on upstream productions (mins) =",
      round(difftime(Sys.time(), t3, units = "mins"), 2),
      " \n"
    ))
    
    # extract only the lines of the dam_rn_dwn where the path is at the head (this is a roundabout
    # way of giving the idsegment for each dam) faster than a spatial query.
    cat(paste("merging back upstream productions with dams \n"))
    datadamjoinrn <-
      object@dam_rn_dwn[object@dam_rn_dwn$vecteurchemin == object@dam_rn_dwn$idsegmentsource,]
    
    # now join this table with upstream productions to get the sum of silver eel produced upstream per dam
    upstream_productions_dam <-
      merge(datadamjoinrn[, c("op_id", "idsegmentsource")],
            upstream_productions,
            by.x = "idsegmentsource",
            by.y = "idsegment")
    
    # get rid of the idsegmentsource
    upstream_productions_dam <-
      rename(upstream_productions_dam, idsegment = idsegmentsource)
    
    object@data <-
      left_join(object@data, upstream_productions, by = "idsegment")
    # And join this to both hpp and dam tables
    
    
    
    
    t4 <- Sys.time()
    query <- glue::glue_sql(
      "SELECT
              code_hydro_station,
              station_idsegment,
              station_q50,
              station_source_flow,
              station_surfacebvm2,
              idsegment,
              idsegment_q50,
              idsegment_source_flow,
              idsegment_surfacebvm2,
              segment_q_1004_10,
              segment_q_1004_20,
              segment_q_1004_30,
              segment_q_1004_40,
              segment_q_1004_50,
              segment_q_1004_60,
              segment_q_1004_70,
              segment_q_1004_75,
              segment_q_1004_80,
              segment_q_1004_90,
              segment_q_1004_95,
              segment_q_1004_975,
              segment_q_1004_99,
              segment_q_0305_10,
              segment_q_0305_20,
              segment_q_0305_30,
              segment_q_0305_40,
              segment_q_0305_50,
              segment_q_0305_60,
              segment_q_0305_70,
              segment_q_0305_80,
              segment_q_0305_90    
              FROM ",object@schema_devalpomi,".",object@table_hydro_segment_quantile,
      .con = con
    )
    object@tableflow <- dbGetQuery(con, query)
    if (any(duplicated(object@tableflow$idsegment)))
      stop(
        sprintf("there are duplicated segments in %s.%s",object@schema_devalpomi,object@table_hydro_segment_quantile)
      )
    cat(paste(
      object@schema_devalpomi,object@table_hydro_segment_quantile,
      " hydro stations segment table stored in @tableflow :",
      nrow(object@tableflow),
      "lines\n"
    ))
    cat(paste(
      "time for query on flow data (mins) =",
      round(difftime(Sys.time(), t4, units = "mins"), 2),
      " \n"
    ))
    
    
    object@tablehppdbeel <-
      left_join(object@tablehppdbeel, upstream_productions_dam, by = "op_id")
    if (length(intersect(object@tablehppdbeel$op_id, upstream_productions_dam$op_id)) == 0) stop(
      "not the same op_id between tablehppdbeel and upstream_production_dam,
                check that you are pointing to the right ressource in join_obstruction_rn_downstream and
                check that you have re-run view_dbeel_hpp and the ressource in join_obstruction_rn_downstream")
    if (any(duplicated(object@tablehppdbeel$ob_id)))
      stop(
        sprintf("there are duplicated ob_id in object@tablehppdbeel after joining with upstream_productions_dams")
      )
    object@tablehppdbeel <-
      left_join(object@tablehppdbeel, object@tableflow, by = "idsegment")
    
    object@datadam <-
      left_join(object@datadam, upstream_productions_dam, by = "op_id")
    object@datadam <-
      left_join(object@datadam, object@tableflow, by = "idsegment")
    
    
    
    # final change to make the uuid consistent
    dbDisconnect(con)
    return(object)
  }
)


# TURBINE MORTALITY METHOD --------------------------------------------------------

#' method to calculate turbine mortalities
#' calculates mortality at dam level and at turbine level
#' @note This function takes as input an object of class BaseEdaRiosRiversegmentsDamTurb. This object
#' @param .formulek = type of formula to apply for Kaplan turbines for salmon
#' "Larinier_Travade_2002" or "Bosc_Larinier_2000" , 
#' Default: 'Larinier_Travade_2002' passed to smolt_mortality_size for salmon
#' @param .formulef = type of formula to apply for Francis turbines 
#' "Larinier_Dartiguelongue_1989" (LD1989) or "Bosc_Larinier_2000" (BL2000) 
#' or 'Tomanova_2023_UDL' or 'Tomanova_2023_QHL', 
#' Default: 'Tomanova_2023_QHL'
#' passed to smolt_mortality_size

#' @returnType Object of class BaseEda
#' @return BaseEdaRiosRiversegmentsDamTurb with mortality_eel and mortality_smolt in slot tablemortalitydam
#' returned as a rate
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com},
# object<-turb_rios
# size_table_eel= hpp_turb[,c("cnsilver150300","cnsilver300450","cnsilver450600","cnsilver600750","cnsilver750")]/
#				rowSums(hpp_turb[,c("cnsilver150300","cnsilver300450","cnsilver450600","cnsilver600750","cnsilver750")])
#		middle_class_eel = c(0.285,0.363,0.523,0.666,0.840)
# size_table_sat= NULL
# middle_class_sat = c(0.15,0.18)
setMethod(
  "turbine_mortality",
  signature = signature("BaseEdaRiosRiversegmentsDamTurb"),
  definition = function(object,
                        size_table_eel = NULL,
                        size_table_sat = NULL,
                        middle_class_eel = c(0.5, 0.7, 0.9),
                        middle_class_sat = c(0.15, 0.18),
                        year = 2023, 
                        .formulek= "Larinier_Travade_2002",
                        .formulef= "Tomanova_2023_QHL") {
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # A - Initialize data from the object ----------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    
    hpp <- object@tablehppdbeel
    within_year <- year>=year(hpp$ob_starting_date) & year < year(hpp$ob_ending_date)
    hpp <- hpp[within_year,]
    
    turbine <- object@tableturbinedbeel  
    turbine <- turbine[turbine$turb_hpp_id %in% hpp$hpp_id, ]
    
    hpp$op_id_pere <-
      hpp$op_id # par defaut l'ouvrage pre est lui meme
    hpp$op_id_pere[!is.na(hpp$op_op_id)]	<-
      hpp$op_op_id[!is.na(hpp$op_op_id)]
    hpp_turb <-
      left_join(hpp, turbine, by = c("hpp_id" = "turb_hpp_id"))
    
    
    if (is.null(size_table_eel))
      size_table_eel <-	data.frame(
        "turb_id" = hpp_turb$turb_id,
        "50" = rep(1 / 3, nrow(hpp_turb)),
        "70" = rep(1 / 3, nrow(hpp_turb)),
        "90" = rep(1 / 3, nrow(hpp_turb))
      )
    
    if (!"turb_id" %in% colnames(size_table_eel)){
      stop ("turb_id must be in the colnames of size_table_eel")
    }
    
    stopifnot(ncol(size_table_eel) == length(middle_class_eel)+1)
    
    
    
    nbna <- sum(is.na(rowSums(size_table_eel[,-match("turb_id",colnames(size_table_eel))])))
    if (nbna > 0) {
      warning(sprintf("There are %s NA values for size_table_eel", nbna))
      
    }
    
    if (is.null(size_table_sat))
      size_table_sat <-
      data.frame(
        "turb_id" = hpp_turb$turb_id,
        "15" = rep(1 / 2, nrow(hpp_turb)),
        "18" = rep(1 / 2, nrow(hpp_turb)))
    
    if (!"turb_id" %in% colnames(size_table_sat)){
      stop ("turb_id must be in the colnames of size_table_sat")
    }
    
    stopifnot(ncol(size_table_sat) == length(middle_class_sat)+1)
    
    nbna <- sum(is.na(rowSums(size_table_sat[,-match("turb_id",colnames(size_table_sat))])))
    if (nbna > 0)
      warning(sprintf("There are %s NA values for size_table_sat", nbna))
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # B - Missing data treatment (initialisation and treatment function) ---------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    
    hpp_turb$typecalca <- NA
    hpp_turb$typecalcs <- NA
    # function to update missing values code if 2_1 and 2_2 will get 2_12
    # along the script we will have vectors of index for reindexing, these will be used to set
    # missing data
    
    
    # Vectors to qualify data
    
    # 2= (supplementary assumption)
    # 2_1 equiment_flow, assumption the turbines have equal flow and turbine flow missing is replaced by hpp max turbine flow
    # 2_2 blades if the number of blades is not there add missing blades
    # 2_3 missing equipment flow
    # 2_4 Calculation of turbine diameter (From Rotation speed and Q)
    # 2_5 Calculation of turbine diameter (From Q)
    # 2_6 Dam_height (not present in HPP table => collected at dam level)
    # 2_7 Rotation speed Francis
    # 2_8 Diameter Francis
    # 3= (full) all data are available for calculations no 2
    # 3= Formula used (in practise will be 1 or 2 for calc)
    # 3_1 applied formula calculation according to .formulek (kaplan) (default is "Larinier_Travade_2002") check  hpp_turb[, "ref_formula_sat"]
    # 3_2 applied formula calculation according to .formulef (francis (default is"Tomanova_2023_QHL")  check  hpp_turb[, "ref_formula_sat"]
    # 3_3 Default for Pelton or VLH 
    # 3_4 =  QND  Eel mortalities Gomes and larinier 2008
    # 3_5 =  QN  Eel mortalities Gomes and larinier 2008
    # 3_7 =  ND  Eel mortalities Gomes and larinier 2008
    # 3_8 =  Taux de mortalit pour les Pelton ou Ichtyocompatibles
    # 4= (Mean.) Average all types : we don't know the type of turbines
    # Average values kaplan 4_1
    # Average values francis 4_2
    # Average values All 4_3
    # 5 Fine grid
    # values will be separated by & (between large categories and _ to separate categories and subcateries and + within subcategories
    #			update_code(c("2&2_1",NA),"2_2") 
    #			# 2&2_1+2_2" "2&2_2"      
    #			update_code(c("2&2_1",NA,"2&2_2"),"3_2")    			 
    #			#"2&2_1&3_2" "3&NA&3_2"  "2&2_2&3_2"
    #			update_code(c("2&2_1","2&2_2+2_3&3_2",NA),"4_2") 
    #     #"4&2_1&4_2"     "4&2_2+2_3&4_2" "4&NA&4_2"  
    # the format should be as below calc & hyp & formula with hyp 
    # that can be separated by +
    # calc is always the main type
    update_code <- function(vector, value) {
      # vector <-c("2_1",NA,"1"); value <-"2_2"
      if (nchar(value) > 1 &
          !grepl("_", value))
        stop("value length > 1 should contain an underscore")
      
      # vectorcodelevel1 is the calculation type
      vectorcodelevel1 <- sapply(strsplit(as.character(vector), "\\&"), function(x)
        x[1])
      # vectorcodelevel2 correspond to hyp
      vectorcodelevel2 <- sapply(strsplit(as.character(vector), "\\&"), function(x)
        x[2])
      vectorcodelevel3 <- sapply(strsplit(as.character(vector), "\\&"), function(x)
        x[3])
      vectorcodelevel1[is.na(vectorcodelevel1)] <-
        "NA" # will not be used but avoid NA
      valuecodelevel1 <- strsplit(value, "_")[[1]][1]
      valuecodelevel2 <- strsplit(value, "_")[[1]][2]
      # if there is no value we want to avoid having missing value
      # so for the first element in vector a dam is either 1 (full), 2 (hyp),
      # 4 mean
      vector[is.na(vector)] <- valuecodelevel1 
      # when calculation = mean it overides any other we replace calc= 2 with calc = 4 
      vector[vectorcodelevel1 == "2" & valuecodelevel1 == "4" ] <-
        paste0("4",
               substring(vector[vectorcodelevel1 == "2" & valuecodelevel1 == "4"],2))
      # the second column (& separator) will always be typ so if 3 and 4 come and 
      # it is empty we put "NA" before any further calculation
      if (as.numeric(valuecodelevel1) > 2) {
        vector[is.na(vectorcodelevel2)] <- paste0(valuecodelevel1, "&NA")
      }
      # Sometimes the calculation has been applied so we have 3.2
      # but the result is NA and we get a 4.2 instead
      if (as.numeric(valuecodelevel1) == 4) {
        vector[!is.na(vectorcodelevel3)] <- 
          gsub(pattern = "&3_.$","",vector[!is.na(vectorcodelevel3)])
      }
      # below if level1 has changed we add a & otherwise we add a +
      vector[vectorcodelevel1 %in% valuecodelevel1] <-
        paste0(vector[vectorcodelevel1 %in% valuecodelevel1], "+", value)
      vector[!vectorcodelevel1 %in% valuecodelevel1] <-
        paste0(vector[!vectorcodelevel1 %in% valuecodelevel1], "&", value)
      # if nothing yet in vector just put the value
      vector[is.na(vector)] <- value
      return(vector)
    }
    
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # Number of turbine per HPP -------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    
    tab_nb_turbines <- as.data.frame(table(hpp_turb$op_id_pere))
    colnames(tab_nb_turbines) <-
      c("op_id_pere", "nb_turbine_entree")
    if ("nb_turbine_entree" %in% colnames(hpp_turb)) {
      hpp_turb <-
        hpp_turb[,-match("nb_turbine_entree", colnames(hpp_turb))]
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
    
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # Change types to only five types from types in dbeel -----------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    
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
      recode(hpp_turb$turb_turbine_type_no_id, !!!level_key)
    
    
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
      cat(paste(
        "The following dams are dams considered with VLH \n",
        paste(
          paste(hpp_turb$id_original[test], hpp_turb$hpp_name[test], sep = ":"),
          collapse = ",\n"
        )
      ))
      hpp_turb$typ_turbine_calcul[test] <- "Ichtyocompatible"
    }
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # B 2.1 flow (2_1) -----------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # The flow in the turbine, correspond the the maximum flow in the turbine
    # but may correspond to equipment flow divided by the number of turbines, when information is missing
    
    naturbQ <-
      is.na(hpp_turb$turb_max_turbine_flow) # turbine Q with NA
    nahppQ <- is.na(hpp_turb$hpp_turb_max_flow)  # hpp Q with NA
    hpp_turb$q_max_q_equipement[!naturbQ] <-
      hpp_turb$turb_max_turbine_flow[!naturbQ]
    test_not  <-
      naturbQ &
      !nahppQ # when turbine flow is not there but we have max turbine flow at the dam
    hpp_turb$q_max_q_equipement[test_not] <-
      hpp_turb$hpp_turb_max_flow[test_not] / hpp_turb$nb_turbine_entree[test_not]
    hpp_turb$typecalca[test_not] <-
      update_code(hpp_turb$typecalca[test_not], "2_1")
    hpp_turb$typecalcs[test_not] <-
      update_code(hpp_turb$typecalcs[test_not], "2_1")
    
    
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # B 2.2 Number of blades (2_2) --------------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # Turbines Kaplan for blade if missing values then 4 blades
    
    test_missing_blades_kaplan <-
      hpp_turb$typ_turbine_calcul == "Kaplan" &
      is.na(hpp_turb$turb_nb_blades)
    hpp_turb[test_missing_blades_kaplan, "typecalca"] <-
      update_code(hpp_turb[test_missing_blades_kaplan, "typecalca"], "2_2")
    hpp_turb[test_missing_blades_kaplan, "typecalcs"] <-
      update_code(hpp_turb[test_missing_blades_kaplan, "typecalcs"], "2_2")
    hpp_turb[which(hpp_turb$typ_turbine_calcul == "Kaplan" &
                     is.na(hpp_turb$turb_nb_blades)), "turb_nb_blades"] <-
      4
    
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # B 2.3 Missing equiment flow (2_3) ---------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # TODO check if we do this
    #Pour les barrages en auto-consommation on met en dbit d'quipement la moyenne des dbits d'quipement o on a les donnes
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
    
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # B 24 25 Turbine diameter recalculation (2_4) (2_5) ------------
    #
    # The diameter of turbines wheel has been calculated with two formulas (Gomes et Larinier, 2008)
    # without flow we are sure to get NA for mortality
    # diameter_mc = diameter measured or calculated
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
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
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # B 26 Dam_height (2_6) ----------------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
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
    
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # B 27 Rotation speed Francis (2_7) --------------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    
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
    
    
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # B 28 diameter Francis (2_8) -----------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    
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
    
    # C - Mortalities calculation -------------------------
    
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # C(a) SALMON MORTALITIES -----------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # C(a) 3_1 default .formulek= "Larinier_Travade_2002" ------
    # C(a) 3_2 default .formulef "Tomanova_2023_QHL" ------
    # C(a) 3_3 Default for Pelton or VLH ---------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    
    # the order must be the order of size_table which is arranged by id
    hpp_turb <- hpp_turb |> arrange(turb_id)
    size_table_sat <- size_table_sat |> arrange(turb_id)
    
    hpp_turb$mortality_smolt <- smolt_mortality_allsize(
      size_table = size_table_sat,
      middle_class = middle_class_sat,
      Dr = hpp_turb$diameter_mc,
      nbblade = hpp_turb$turb_nb_blades,
      typ = hpp_turb$typ_turbine_calcul,
      H = hpp_turb$turb_hpp_height,
      N = hpp_turb$turb_rotation_speed,
      Q = hpp_turb$q_max_q_equipement,
      formulek = .formulek,
      formulef = .formulef,
      return_type = "vector"
    )
    
    
   
    # Kaplan
    indexk <-
      hpp_turb$typ_turbine_calcul == "Kaplan" &
      !is.na(hpp_turb$diameter_mc) & !is.na(hpp_turb$turb_nb_blades)
    hpp_turb[indexk, "typecalcs"] <-
      update_code(hpp_turb[indexk, "typecalcs"], "3_1")
    hpp_turb[indexk, "ref_formula_sat"] <- .formulek
    
    
    # Francis
    indexf <-
      hpp_turb$typ_turbine_calcul == "Francis" &
      !is.na(hpp_turb$turb_hpp_height) &
      !is.na(hpp_turb$diameter_mc) &
      !is.na(hpp_turb$turb_rotation_speed)
    hpp_turb[indexf, "typecalcs"] <-
      update_code(hpp_turb[indexf, "typecalcs"], "3_2")
    hpp_turb[indexf, "ref_formula_sat"] <- .formulef
    
    # Other
    indexo <-
      hpp_turb$typ_turbine_calcul %in% c("Pelton", "Ichtyocompatible", "Wheel") &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb[indexo, "typecalcs"] <-
      update_code(hpp_turb[indexo, "typecalcs"], "3_3")
    
    indexop <-
      hpp_turb$typ_turbine_calcul %in% c("Pelton") &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb[indexop, "ref_formula_sat"] <- "pelton 100%"
    indexoi <-
      hpp_turb$typ_turbine_calcul %in% c("Ichtyocompatible") &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb[indexoi, "ref_formula_sat"] <- "Ichtyocompatible 0%"
    
    indexow <-
      hpp_turb$typ_turbine_calcul %in% c("Wheel") &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb[indexow, "ref_formula_sat"] <- "Wheel 0%"
    
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # C(b) EEL MORTALITIES CALCULATIONS -----------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # C(b) 34 35 36 37 Eel mortalities Gomes and larinier 2008 QND=3_4 QN=3_5  ND=3_6 francis=3_7 other turbines=3_8 -----
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    
    hpp_turb$q_vit_dia <- NA
    idxQND <-
      !is.na(hpp_turb$q_max_q_equipement) &
      !is.na(hpp_turb$turb_rotation_speed) &
      !is.na(hpp_turb$diameter_mc)
    hpp_turb$q_vit_dia[idxQND] <- "QND"
    
    idxQN <-
      !is.na(hpp_turb$q_max_q_equipement) &
      !is.na(hpp_turb$turb_rotation_speed) &
      is.na(hpp_turb$diameter_mc)
    hpp_turb$q_vit_dia[idxQN] <- "QN"
    
    idxND <-
      is.na(hpp_turb$q_max_q_equipement) &
      !is.na(hpp_turb$turb_rotation_speed) &
      !is.na(hpp_turb$diameter_mc)
    hpp_turb$q_vit_dia[idxND] <- "ND"
    
    size_table_eel <- size_table_eel|> arrange(turb_id)
    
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
    
    indexk <-
      hpp_turb$typ_turbine_calcul == "Kaplan" &
      !is.na(hpp_turb$diameter_mc) & !is.na(hpp_turb$turb_nb_blades)
    hpp_turb[idxQND &
               indexk, "typecalca"] <-
      update_code(hpp_turb[idxQND & indexk, "typecalca"], "3_4")
    hpp_turb[idxQND &
               indexk, "ref_formula_ang"] <- "Gomes_Larinier_2008 (QND)"
    
    hpp_turb[idxQN &
               indexk, "typecalca"] <-
      update_code(hpp_turb[idxQN & indexk, "typecalca"], "3_5")
    hpp_turb[idxQN &
               indexk, "ref_formula_ang"] <- "Gomes_Larinier_2008 (QN)"
    
    hpp_turb[idxND &
               indexk, "typecalca"] <-
      update_code(hpp_turb[idxND & indexk, "typecalca"], "3_6")
    hpp_turb[idxND &
               indexk, "ref_formula_ang"] <- "Gomes_Larinier_2008 (ND)"
    
    
    indexf <-
      hpp_turb$typ_turbine_calcul == "Francis" &
      !is.na(hpp_turb$turb_hpp_height) &
      !is.na(hpp_turb$diameter_mc) &
      !is.na(hpp_turb$turb_rotation_speed)
    hpp_turb[indexf, "ref_formula_ang"] <- "Bosc_Larinier_2000"
    hpp_turb[indexf, "typecalca"] <-
      update_code(hpp_turb[indexf, "typecalca"], "3_7")
    
    indexo <-
      hpp_turb$typ_turbine_calcul %in% c("Pelton", "Ichtyocompatible", "Wheel") &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb[indexo, "typecalca"] <-
      update_code(hpp_turb[indexo, "typecalca"], "3_8")
    
    indexop <-
      hpp_turb$typ_turbine_calcul %in% c("Pelton") &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb[indexop, "ref_formula_ang"] <- "pelton 100%"
    
    indexoi <-
      hpp_turb$typ_turbine_calcul %in% c("Ichtyocompatible") &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb[indexoi, "ref_formula_ang"] <- "Ichtyocompatible 0%"
    
    indexow <-
      hpp_turb$typ_turbine_calcul %in% c("Wheel") &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb[indexow, "ref_formula_ang"] <- "Wheel 0%"
    
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # D - Replacing missing with average values --------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    mean_per_type <- hpp_turb %>%
      select(typ_turbine_calcul, mortality_smolt, mortality_eel) %>%
      group_by(typ_turbine_calcul) %>%
      dplyr::summarize(
        mean_smolt = mean(mortality_smolt, na.rm = TRUE),
        mean_eel = mean(mortality_eel, na.rm = TRUE),
        sd_smolt = sd(mortality_smolt, na.rm = TRUE),
        sd_eel = sd(mortality_eel, na.rm = TRUE),
        .groups = "drop"
      )
    mean_global <-
      hpp_turb %>% select(typ_turbine_calcul, mortality_smolt, mortality_eel) %>%
      filter(typ_turbine_calcul != "Ichtyocompatible") %>%
      dplyr::summarize(
        mean_smolt = mean(mortality_smolt, na.rm = TRUE),
        mean_eel = mean(mortality_eel, na.rm = TRUE),
        sd_smolt = sd(mortality_smolt, na.rm = TRUE),
        sd_eel = sd(mortality_eel, na.rm = TRUE),
        .groups = "drop"
      )
    
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # D 41 Average values kaplan 4_1 ------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # D 41 smolt  -----------
    index_recalc_sk2 <-
      is.na(hpp_turb$mortality_smolt) &
      hpp_turb$typ_turbine_calcul == "Kaplan" &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb$mortality_smolt[index_recalc_sk2] <-
      as.numeric(mean_per_type[mean_per_type$typ_turbine_calcul == "Kaplan", "mean_smolt"])
    hpp_turb[index_recalc_sk2, "typecalcs"] <-
      update_code(hpp_turb[index_recalc_sk2, "typecalcs"], "4_1")
    hpp_turb[index_recalc_sk2, "ref_formula_sat"] <- "Mean Kaplan"
    # D 41 eel -----------
    index_recalc_ak2 <-
      is.na(hpp_turb$mortality_eel) &
      hpp_turb$typ_turbine_calcul == "Kaplan" &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb$mortality_eel[index_recalc_ak2] <-
      as.numeric(mean_per_type[mean_per_type$typ_turbine_calcul == "Kaplan", "mean_eel"])
    hpp_turb[index_recalc_ak2, "typecalca"] <-
      update_code(hpp_turb[index_recalc_ak2, "typecalca"], "4_1")
    hpp_turb[index_recalc_ak2, "ref_formula_ang"] <- "Mean Kaplan"
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # D 42 Average values francis 4_2 -------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    
    # D 42 smolt -----------
    index_recalc_sf2 <-
      is.na(hpp_turb$mortality_smolt) &
      hpp_turb$typ_turbine_calcul == "Francis" &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb$mortality_smolt[index_recalc_sf2] <-
      as.numeric(mean_global[mean_per_type$typ_turbine_calcul == "Francis", "mean_smolt"])
    hpp_turb[index_recalc_sf2, "typecalcs"] <-
      update_code(hpp_turb[index_recalc_sf2, "typecalcs"], "4_2")
    hpp_turb[index_recalc_sf2, "ref_formula_sat"] <- "Mean Francis"
    # D 42 eel  -----------
    index_recalc_af2 <-
      is.na(hpp_turb$mortality_eel) &
      hpp_turb$typ_turbine_calcul == "Francis" &
      !is.na(hpp_turb$typ_turbine_calcul)
    hpp_turb$mortality_eel[index_recalc_af2] <-
      as.numeric(mean_per_type[mean_per_type$typ_turbine_calcul == "Francis", "mean_eel"])
    hpp_turb[index_recalc_af2, "typecalca"] <-
      update_code(hpp_turb[index_recalc_af2, "typecalca"], "4_2")
    hpp_turb[index_recalc_af2, "ref_formula_ang"] <- "Mean Francis"
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # D 43 Average values All 4_3 -------------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    
    # D 43 smolt ---------------
    index_recalc_sa2 <-
      is.na(hpp_turb$mortality_smolt) &
      (is.na(hpp_turb$typ_turbine_calcul) |
         hpp_turb$typ_turbine_calcul == "Other")
    hpp_turb$mortality_smolt[index_recalc_sa2] <-
      as.numeric(mean_global$mean_smolt)
    hpp_turb[index_recalc_sa2, "typecalcs"] <-
      update_code(hpp_turb[index_recalc_sa2, "typecalcs"], "4_3")
    hpp_turb[index_recalc_sa2, "ref_formula_sat"] <- "Mean all turbines"
    # D 43 eel -------------------------
    index_recalc_aa2 <-
      is.na(hpp_turb$mortality_eel) &
      (is.na(hpp_turb$typ_turbine_calcul) |
         hpp_turb$typ_turbine_calcul == "Other")
    hpp_turb$mortality_eel[index_recalc_aa2] <-
      as.numeric(mean_global$mean_eel)
    hpp_turb[index_recalc_aa2, "typecalca"] <-
      update_code(hpp_turb[index_recalc_aa2, "typecalca"], "4_3")
    hpp_turb[index_recalc_aa2, "ref_formula_ang"] <- "Mean all turbines"
    
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # E - 5 Grids 5 ---------------------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    
    
    
    indx_grillefine <-
      !is.na(hpp_turb$hpp_bar_rack_space) &
      hpp_turb$hpp_bar_rack_space <= 15
    hpp_turb$typecalca[indx_grillefine] <- 5
    hpp_turb$typecalcs[indx_grillefine] <- 5
    hpp_turb[indx_grillefine, "mortality_eel"] <- 0
    hpp_turb[indx_grillefine, "mortality_smolt"] <- 0
    hpp_turb[indx_grillefine, "ref_formula_ang"] <- "Bar rack space <=15, mortality =0"
    hpp_turb[indx_grillefine, "ref_formula_sat"] <- "Bar rack space <=15, mortality =0"
    
    tt <- split(x = hpp_turb[,c("id_original","turb_id","typ_turbine_calcul")],
                f = ~ id_original + turb_id+ typ_turbine_calcul)
    
    #			hpp_turb$typecalca[indx_enservice]<-6
    #			hpp_turb$typecalcs[indx_enservice]<-6
    #			hpp_turb[indx_enservice,"mortalite_ang"]<-0
    #			hpp_turb[indx_enservice,"mortalite_sat"]<-0
    
    object@tablemortalityturbine <- hpp_turb
    
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # Treatment per dam -------------
    #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
    # mortality corresponds to the weighted sum of  mortality according to the flow
    #TODO find a way to point to the HPP not the dam
    #todo FIND A WAY TO DEAL WITH CROSS REFERENCE
    tablemortalitydam <-					hpp_turb %>%
      mutate(op_id_pere = {
        list = is.na(op_id_pere)
        replace(op_id_pere, list, op_id)
      }) %>%
      select(op_id_pere,
             mortality_eel,
             mortality_smolt,
             q_max_q_equipement) %>%
      group_by(op_id_pere) %>%
      #					mutate(
      #							q_max_q_equipement ={
      #								mask=is.na(q_max_q_equipement)
      #								replace(q_max_q_equipement,mask,1)
      #							})  %>%
      # in some cases grid get attached from ROE because they have an usage hydropower.
      # using na.rm we remove those lines but take that risk not to have the full power if turbines are missing
      dplyr::summarize(
        mortality_eel = sum(mortality_eel * q_max_q_equipement, na.rm = TRUE) / sum(q_max_q_equipement, na.rm =
                                                                                      TRUE),
        mortality_smolt = sum(mortality_smolt * q_max_q_equipement, na.rm =
                                TRUE) / sum(q_max_q_equipement, na.rm = TRUE),
        q_equipment_dam = sum(q_max_q_equipement),
        .groups = "drop"
      ) %>%
      mutate(mortality_eel = mortality_eel / 100,
             mortality_smolt = mortality_smolt / 100)
    
    # finish and give one value per dam
    
    object@tablemortalitydam <- tablemortalitydam
    return(object)
  }
)



















##' This method will get upstream idsegment from EDA for a given drain
##' @returnType object of class BaseEdaRiosmodel
##' @return BaseEdaRiosmodel
##' @author cedric.briand
##' for debug object<-BaseEdaRiosRiversegmentsDamTurb #object<-ba
##' idsegment_=119020 #BAIGTS
#setMethod("upstream_segments",signature=signature("BaseEdaRiosRiversegmentsDamTurb"),definition=function(object){
#
#			vecteur_idsegment<-object@tablehppdbeel$idsegment
#			#vecteur_idsegment<-vecteur_idsegment[!is.na(vecteur_idsegment)]
#			requete<-new("RequeteODBC")
#			requete@open<-TRUE
#			requete@baseODBC<-baseODBCdevalpomi # baseODBCRios change 2013 call on lb only
#			nligne<-length(vecteur_idsegment)
#			# I load the data in a matrix of vector with one column
#			patemat<-matrix(list(),nrow=nligne,ncol=1)
#			progres<-winProgressBar(title = "progression upstream_segments",
#					label = paste("progression",
#							min = 0,
#							max = 1),
#					initial = 0,
#					width = 400)
#			for (i in 1:nligne){
#				idsegment<-vecteur_idsegment[i]
#				requete@sql<-str_c('select Rios.upstream_segments(',idsegment,');')
#				requete<-connect(requete)
#				patemat[i,1][[1]]<-requete@query[,1]
#				len<-length(requete@query[,1])
#				setWinProgressBar(progres,
#						i/nligne,
#						label = str_c("sgcur :",idsegment,"(",len,")  n=",i,"/",nligne))
#			}
#			odbcCloseAll()
#			close(progres)
#			object@datadam<-patemat
#			rm(patemat)
#			return(object)
#		})



# SEGMENT_MORTALITY METHOD ---------------------------------------------------------------------------------------

#' this function applies mortality for each segment
#' @param seaidsegment the vector of seaidsegment to work with, e.g. for the Adour seaidsegment=c('FR118671')
#' @param migrationflow A vector of chosen Qi and their migration rate
#' @param default_mortality Either NULL,  or a named vector of an assumption dam mortality per Qi,
#' @param year The year when we calculate the mortality
#' @param species Either eel or sat
#'  run a first time with NULL to get the average assigned under "default_mortality" in the main environment
#' This function will first select the Qi (among existing list Q10 Q20 Q30 Q40 Q50 Q60 Q70 Q75 Q80 Q90 Q95 Q975 Q99)
#' That have been selected in the migration vector...
#' Then it will narrow down the dataset to the seaidsegment selected (the class loads initially all data for France, Spain and Portugal
#' It will perform the calculation of morality per segment by selecting all dams present on the downstream path of each segment
#' It will also calculate the mortality at each dam by using the previous segment mortality and removing the mortality corresponding to
#' the previous dams
#' object <- turb_rios
#' seaidsegment <- 'FR118671'
#' migrationflow=tmigration_flow[7,] # Vilaine predicitons
#' default_mortality =NULL
setMethod(
  "segment_mortality",
  signature = signature("BaseEdaRiosRiversegmentsDamTurb"),
  definition = function(object,
                        seaidsegment = c('FR118671'),
                        migrationflow,
                        default_mortality = NULL,
                        year = 2023,
                        species="eel") {
    # 1 - Reducing class flow to those chosen in migration flow ------------------
    # *******************************************************************************
    if (species == "eel") {
      Qcol <-
        colnames(object@datadam)[grepl("_q_1004", colnames(object@datadam))]
    } else {
      Qcol <-
        colnames(object@datadam)[grepl("_q_0305", colnames(object@datadam))]
    }
    cols_to_remove <-
      Qcol[!gsub("segment_", "", Qcol) 	 %in% 	colnames(migrationflow)[2:ncol(migrationflow)]]
    object@datadam <-
      object@datadam %>% select(-all_of(cols_to_remove))
    object@tablehppdbeel <-
      object@tablehppdbeel %>% select(-all_of(cols_to_remove))
    object@tablemortalityturbine <-
      object@tablemortalityturbine %>% select(-all_of(cols_to_remove))
    #str(migrationflow)
    
    if (!is.null(default_mortality)) {
      if (!is.vector(default_mortality))
        stop("default_mortality should be a vector or a NULL")
      if (length(default_mortality) != (ncol(migrationflow) - 1))
        stop(
          paste(
            "default_mortality should be of length",
            (ncol(migrationflow) - 1),
            "but has currently",
            length(default_mortality),
            "elements"
          )
        )
    }
    
    # 2 - Reducing the data set to within the basin  -----------------------------
    # *******************************************************************************
    
    cat("reducing to seaidsegment",
        paste(seaidsegment, collapse = ","),
        "\n")
    object@data <-
      object@data[object@data$seaidsegment %in% seaidsegment, ]
    # idsegment in table data must be the primary key, unique
    cat(nrow(object@data), " idsegments in basin \n")
    if (any(duplicated(object@data$idsegment)))
      stop(
        "idsegment should be the primary key in object@data there are repeated object@data$idsegment"
      )
    
    object@dam_rn_dwn <-
      object@dam_rn_dwn[object@dam_rn_dwn$idsegmentsource %in% object@data$idsegment,]
    
    cat(
      nrow(object@dam_rn_dwn),
      "path retained in the downstream path table (object@dam_rn_dwn)\n"
    )
    
    # within downtream segments, filter only segments that correspond the the head (not the path) and join them back to the
    # datadam to get the idsegment of each dam
    join_dam_rn <-
      object@dam_rn_dwn %>% filter(vecteurchemin == idsegmentsource)
    
    
    object@datadam <-
      object@datadam[object@datadam$op_id %in%	join_dam_rn$op_id, ] 
    
    # 2023 : filtration des données par rapport à l'année
    within_year <- year>=year(object@datadam$ob_starting_date) & year < year(object@datadam$ob_ending_date)
    object@datadam <- object@datadam[within_year, ]
    
    cat(sprintf("%s rows for dam table in year %s\n",nrow(object@datadam), year))
    
    object@tablehppdbeel <-
      object@tablehppdbeel[object@tablehppdbeel$op_id %in%	join_dam_rn$op_id, ]
    
    object@tablehppdbeel <- object@tablehppdbeel[object@tablehppdbeel$ob_id %in% object@datadam$ob_id,]
    
    cat(sprintf("%s rows for hpp table in year %s\n",nrow(object@tablehppdbeel), year))
    
    
    # at the end of the turbine_mortality method, the op_id_pere is replaced by op_id when op_id_pere is NA
    # so the dam corresponds either to the "father" dam or to the dam itself.
    object@tablemortalitydam <-
      object@tablemortalitydam[object@tablemortalitydam$op_id_pere %in%	join_dam_rn$op_id, ]
    cat(nrow(object@tablemortalitydam),
        "rows for tablemortalitydam table \n")
    
    object@tablemortalityturbine <-
      object@tablemortalityturbine[object@tablemortalityturbine$op_id %in%	join_dam_rn$op_id, ]
    cat(nrow(object@tablemortalityturbine),
        "rows for tablemortalityturbine table \n")
    
    
    # 	3 - Calculate mortality for each dam according to the flow   -----------------------------
    # **************************************************************************************************
    
    # Calculate a matrix of mortalities values per flow for this we need the classified flows
    # stored in tablehppdbeel
    
    varQ <- ifelse(species=="eel", "segment_q_1004","segment_q_0305")
    object@tablemortalitydam <- inner_join(
      object@tablemortalitydam,
      object@tablehppdbeel %>%
        select(c(
          starts_with(varQ),
          "op_id",
          "idsegment_q50"
        )),
      by = c("op_id_pere" = "op_id")
    )
    
    # proportion turbined flow, one row per dam, one column per Qi
    
    p_turb <- prop_turb(
      Q = (object@tablemortalitydam %>% select(starts_with(varQ))),
      Qequipment = object@tablemortalitydam$q_equipment_dam,
      Qmodule = object@tablemortalitydam$idsegment_q50,
      Prop_preserve = object@tablemortalitydam$prop_preserve
    )
    
    
    # table of mortality, one row per dam, one column per Qi
    
    if (species == "eel") {
      mortality <-
        p_turb * base::matrix(
          rep(object@tablemortalitydam$mortality_eel,	ncol(p_turb)),
          ncol = ncol(p_turb),
          nrow = nrow(p_turb)
        )
      colnames(mortality) <-
        gsub("segment", "mortality", colnames(mortality))
    } else {
      mortality <-
        p_turb * base::matrix(
          rep(object@tablemortalitydam$mortality_smolt,	ncol(p_turb)),
          ncol = ncol(p_turb),
          nrow = nrow(p_turb)
        )
      colnames(mortality) <-
        gsub("segment", "mortality", colnames(mortality))
    }
    # the fist time we run the function, set default_mortality parameter to NULL to get
    # a vector "default_mortality" assigned in the main environment
    
    na_index <- which(is.na(mortality[, 1]))
    
    if (is.null(default_mortality)) {
      default_mortality <- apply(mortality, 2, mean, na.rm = TRUE)
      mortality$mode <- "calculated"
      mortality$mode[na_index] <- "unknown"
      assign("default_mortality", default_mortality, envir = .GlobalEnv)
      cat(
        "Assigning average mortality levels to the main environment, type `default_mortality` to get it \n"
      )
    } else {
      mortality[na_index,] <-
        matrix(
          rep(default_mortality, length(na_index)),
          nrow = length(na_index),
          ncol = ncol(mortality)
        )
      mortality$mode <- "calculated"
      mortality$mode[na_index] <- "inputted"
    }
    
    object@tablemortalitydam <-
      cbind(object@tablemortalitydam, mortality)
    
    mortality <-
      cbind(mortality, "op_id" = object@tablemortalitydam$op_id_pere)
    
    # 4 - Calculate mortality at the segment level    -----------------------------
    # *******************************************************************************
    
    
    dam_rn_dwn_hpp_only <-
      object@dam_rn_dwn[object@dam_rn_dwn$op_id %in% object@tablehppdbeel$op_id,]
    dam_rn_dwn_hpp_only <-
      left_join(dam_rn_dwn_hpp_only, mortality, by = "op_id")
    
    cumprod_survival <- function(X)
      prod(1 - X, na.rm = TRUE)
    
    result <-			dam_rn_dwn_hpp_only %>%
      pivot_longer(
        cols = starts_with("mortality"),
        names_prefix = "mortality_",
        names_to = "Qi",
        values_to = "mortality"
      ) %>% 
      group_by(idsegmentsource, Qi) %>%
      dplyr::summarize(mort_idsegment = 1 - cumprod_survival(mortality),
                       .groups = "drop") %>%
      pivot_wider(
        names_from = c("Qi"),
        values_from = "mort_idsegment",
        names_prefix = "mortality_"
      ) %>%
      rename(idsegment = idsegmentsource)
    
    object@data <- left_join(object@data, result, by = "idsegment")
    
    # the final mortality rate depends on the migration per Qi, it's a matrix produce, that only gets one value per line
    
    object@data$mort_rate <-
      as.vector(object@data %>% select(starts_with("mortality_")) %>%
                  as.matrix()	%*%
                  t(as.matrix(migrationflow %>% select(-loc))))
    if (species == "eel"){   
      object@data$nb_mort <-
        object@data$nsilver * object@data$mort_rate
    } else {
      object@data$nb_mort <-
        object@data$prod_mod_actu * object@data$mort_rate
    }
    
    
    #			5 - Calculation of the the mortality of each dam (in number) ----------------------------------
    # **************************************************************************************************
    # 					This calculation uses the mortality downstream from a segment, to correct all mortalities
    #           Upstream, it also loops within a segment if there are several dams... The net survival upstream
    # 					is calculated by removing the effect of all dams downstream including the dam itself
    
    
    # before the loop create the necessary colname vector
    
    col_net_survival <-
      colnames(object@tablemortalitydam)[grepl(varQ, colnames(object@tablemortalitydam))]
    col_net_survival <-
      gsub("segment", "net_survival", col_net_survival)
    
    # table getting rid of joined dams (we want only one per hpp complex)
    ouvrages_pere <- object@tablehppdbeel  %>%
      inner_join(object@tablemortalitydam %>%
                   select(c(
                     "op_id_pere", starts_with("mortality")
                   )) %>%
                   rename(op_id = op_id_pere),
                 by = "op_id")
    
    object@tablemortalitydam$production_upstream <- NA
    object@tablemortalitydam$net_production_upstream <- NA
    
    
    
    progres <-
      txtProgressBar(
        title = "Calculate mortality at each dam (including upstream dam effect)",
        label = paste("progression",
                      min = 0,
                      max = 1),
        initial = 0,
        width = 400
      )
    z <- 0
    zmax = length(unique(ouvrages_pere$idsegment))
    # idsegment. <- 'FR121031'
    
    for (idsegment. in unique(ouvrages_pere$idsegment)) {
      z = z + 1        
      indices = which(ouvrages_pere$idsegment == idsegment.)
      op_ids <- ouvrages_pere$op_id[indices]
      id_original <- ouvrages_pere$id_original[indices]
      
      setTxtProgressBar(progres,
                        z / zmax,
                        label = str_c("idsegment :", idsegment., " n=", z, "/", zmax))
      
      
      # ouvrage segments are arranged from downstream
      ouvrages_segment <-
        ouvrages_pere %>% filter(idsegment == idsegment.) %>%
        # join with the table dam_rn_dwn screened to extract only distinct values
        inner_join(
          dam_rn_dwn_hpp_only %>%
            select(op_id, position_ouvrage_segment) %>%
            filter(op_id %in% op_ids) %>% distinct(),
          by = "op_id"
        ) %>%
        arrange(position_ouvrage_segment)
      
      # this calculates cumulated survival within an idsegment, starting from downstream
      # for all Qi initial values currently this just applies 1-X
      
      cum_within_segment_survival <-			ouvrages_segment %>%
        select(starts_with("mortality_q"), op_id) %>%
        pivot_longer(
          cols = starts_with("mortality"),
          names_prefix = "mortality_",
          names_to = "Qi",
          values_to = "mortality"
        ) %>%
        group_by(op_id, Qi) %>%
        dplyr::summarize(surv_cum_withinidsegment = cumprod_survival(mortality),
                         .groups = "drop") %>%
        pivot_wider(
          names_from = c("Qi"),
          values_from = "surv_cum_withinidsegment",
          names_prefix = "mortality_"
        )
      
      # now apply cumulated survival within segment, so downstream (first row) don't change just keep the mortality of the dam
      # cumulated survivals
      # 1- downstream - S1
      # 2- S1*S2
      # 3- S1*S2*S3
      if (nrow(cum_within_segment_survival) > 1) {
        nc <- ncol(cum_within_segment_survival) # number of columns
        for (rr in 2:nrow(cum_within_segment_survival)) {
          cum_within_segment_survival[rr, 2:nc] <-
            cum_within_segment_survival[rr - 1, 2:nc] * cum_within_segment_survival[rr, 2:nc]
        }
      }
      
      # What is the downstream path ?  we use dam_rn_dwn to extract it
      # it corresponds to the path from idsegmentsource, but as there was a join with many dams
      # we run a distinct()
      
      downstream_path <- object@dam_rn_dwn %>%
        filter(idsegmentsource %in% idsegment.) %>%
        select(vecteurchemin)  %>%
        distinct() %>% pull()
      
      # What is the upstream path ?  we use dam_rn_dwn to extract it
      # Any segment that has the segment in its downstream path (vecteurchemin)
      
      upstream_path <- object@dam_rn_dwn %>%
        filter(vecteurchemin %in% idsegment.) %>%
        select(idsegmentsource)  %>%
        distinct() %>% pull()
      
      # the downstream path includes the dams present within the current idsegment
      #  we don't want them included there
      
      ouvrages_aval <-
        ouvrages_pere[ouvrages_pere$idsegment %in% downstream_path &
                        ouvrages_pere$idsegment != idsegment.,]
      
      if (nrow(ouvrages_aval) > 0) {
        # downstream survival, a matrix of downstream survival per Qi
        # this is a matrix dim 1 Qi
        
        survival_downstream <-
          ouvrages_aval %>% select(starts_with("mortality_q")) %>%
          pivot_longer(
            cols = starts_with("mortality"),
            names_prefix = "mortality_",
            names_to = "Qi",
            values_to = "mortality"
          ) %>%
          group_by(Qi) %>%
          dplyr::summarize(surv_cum_downsteam_idsegment = cumprod_survival(mortality),
                           .groups = "drop") %>%
          pivot_wider(
            names_from = c("Qi"),
            values_from = "surv_cum_downsteam_idsegment",
            names_prefix = "mortality_"
          ) %>%
          as.matrix()
        
      } else {
        # matrix dim 1, nQi
        survival_downstream  <-
          matrix(rep(1, ncol(migrationflow) - 1),
                 nrow = 1,
                 ncol = ncol(migrationflow) - 1)
      }
      
      # we multiply by survival within the drain, this survival includes the dam itself
      # as upstream segments have applied its mortality in the calculation of mortality per segment
      # and also the mortality of the dams downstream.
      
      # A matrix giving the downstream survival of each dam including itself
      #(to remove from upstream segments calculation)
      # we multiply (sweep applies to each) line, the survival_downstream (= a vector)
      # with the matrix of survival in a segment
      
      mat_cum_within_segment_survival <-
        as.matrix(cum_within_segment_survival %>% select(-op_id))
      
      # this is the survival to the dam, by dividing by this we obtain the survival only for the dams located
      # upstream
      
      survival_segment <-
        sweep(mat_cum_within_segment_survival,
              2,
              as.vector(survival_downstream),
              `*`)
      
      # 6 - Calculation for the basin upstream from the dam --------------------
      
      # this is the survival in upstream segments multiplied by the number of silver of each segment
      # the multiplication is applied rowwise, one line per segment
      # this applies to all dams in the idsegment so outside the loop
      
      survival_upstream <- object@data %>%
        filter(idsegment %in% upstream_path) %>%
        select(starts_with("mortality_q")) %>%
        mutate_all(function(X)
          (1 - X)) %>% as.matrix()
      
      if (species == "eel") {
        n_fish_upstream <- object@data %>%
          filter(idsegment %in% upstream_path) %>%
          select("nsilver") %>% pull()
      } else {
        n_fish_upstream <- object@data %>%
          filter(idsegment %in% upstream_path) %>%
          select("prod_mod_actu") %>% pull()
      }
      #				this is cnsilver but all rows
      
      # net_survival_upstream = survival upstream / survival segment
      # net_production_upstream = net_survival * nsilver
      
      
      for (d in nrow(ouvrages_segment)) {
        op_id. <- ouvrages_segment$op_id[d]
        net_survival_upstream <-
          sweep(survival_upstream, MARGIN = 2, survival_segment[d , ], `/`)
        net_production_upstream <-
          sweep(net_survival_upstream, MARGIN = 1, n_fish_upstream, `*`)
        net_production_upstream <-
          colSums(net_production_upstream, na.rm = TRUE)
        object@tablemortalitydam[object@tablemortalitydam$op_id == op_id., "production_upstream"] <-
          sum(n_fish_upstream, na.rm = TRUE)
        object@tablemortalitydam[object@tablemortalitydam$op_id == op_id., col_net_survival] <-
          net_production_upstream
        
      } # end for loop per dam
    } # end for loop segment
    
    close(progres)
    
    # 7 - Tidy up, calculate summary variables for the whole table --------------------------------------
    # **************************************************************************************************
    mat_net_nb_killed <-
      object@tablemortalitydam %>% select(starts_with("net_survival")) %>%
      as.matrix()	*
      object@tablemortalitydam %>% select(starts_with("mortality_q")) %>% as.matrix()
    colnames(mat_net_nb_killed) <-
      gsub("net_survival",
           "pot_nb_killed",
           colnames(mat_net_nb_killed))
    #object@tablemortalitydam <- cbind(object@tablemortalitydam, mat_net_nb_killed)
    # weighted average of net nb killed accross Qi
    
    object@tablemortalitydam$net_nb_killed <-
      mat_net_nb_killed %*% 	t(as.matrix(migrationflow %>% select(-loc))) %>%
      as.vector()
    
    # potential number killed (Prod_upstream[] * MortQi[]) %*% migration_flow
    # this is the max kill possible if upstream turbines are closed
    
    object@tablemortalitydam$potential_nb_killed <-
      (
        object@tablemortalitydam$production_upstream	%>% replace(is.na(.), 0)
        *
          object@tablemortalitydam %>%
          select(starts_with("mortality_q")) %>% as.matrix()
      ) %*%
      t(as.matrix(migrationflow %>% select(-loc))) %>%
      as.vector()
    
    # Finally we write tablemortalitydam
    
    object@tablemortalitydam$mort_rate <- as.vector(
      object@tablemortalitydam %>% select(starts_with("mortality_q")) %>% as.matrix()	%*%
        t(as.matrix(migrationflow %>% select(-loc)))
    )
    
    if (round(sum(object@data$nb_mort, na.rm = TRUE)) != round(sum(object@tablemortalitydam$net_nb_killed, na.rm =
                                                                   TRUE)))
      print(
        str_c(
          "Attention : sum(object@data$nb_mort)=",
          round(sum(object@data$nb_mort, na.rm = TRUE)),
          " sum(object@tablemortalitydam$net_nb_killed)=",
          round(sum(
            object@tablemortalitydam$net_nb_killed, na.rm = TRUE
          )),
          " this is expected, the within segment calculation removes some fishes"
        )
      )
    
    cat(
      str_c(
        "Average turbine mortality per segment on migration pathways \n",
        "for the basin portion located upstream from the first HPP dam = ",
        round(mean(object@data$"mort_rate", na.rm = TRUE), 2),
        "\n"
      )
    )
    
    mort_rate_all <- object@data$"mort_rate"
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
    
    nb_mort <- sum(object@data$nb_mort, na.rm = TRUE)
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
        object@tablemortalitydam$mort_rate, na.rm = TRUE
      ), 2),
      "\n"
    ))
    
    cat(
      str_c(
        "Average mortality rate (within turbines only) for fish passing in the turbines =",              
        ifelse(species=="eel",
               round(mean(object@tablemortalitydam$mortality_eel,na.rm = TRUE),2),
               round(mean(object@tablemortalitydam$mortality_smolt,na.rm = TRUE),2)                  
        ),
        "\n"
      )
    )
    
    cat(
      str_c(
        "Average mortality rate (within turbines only and non zero values) for fish passing in the turbines =",
        ifelse(species=="eel",
               round(mean(object@tablemortalitydam$mortality_eel[object@tablemortalitydam$mortality_eel > 0 &
                                                                   !is.na(object@tablemortalitydam$mortality_eel)], na.rm =TRUE), 2),
               round(mean(object@tablemortalitydam$mortality_smolt[object@tablemortalitydam$mortality_smolt > 0 &
                                                                     !is.na(object@tablemortalitydam$mortality_smolt)], na.rm =TRUE), 2)
        ),
        "\n")
      
    )
    
    
    if (species == "eel") {
      nsilver <- sum(object@data$nsilver, na.rm = TRUE)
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
        sum(object@data$nsilver[is.na(object@data$"mort_rate")], na.rm = TRUE)
      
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
      prod_mod_actu <- sum(object@data$prod_mod_actu, na.rm = TRUE)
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
        sum(object@data$prod_mod_actu[is.na(object@data$"mort_rate")], na.rm = TRUE)
      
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
      "mean_tau_zetta_up" = round(mean(object@data$"mort_rate", na.rm = TRUE), 3),
      "mean_tau_zetta" = round(mean(mort_rate_all, na.rm = TRUE), 3),
      "Ndagger(sumnbmort)" = round(sum(nb_mort, na.rm = TRUE)),
      "Ndagger" = round(sum(
        object@tablemortalitydam$net_nb_killed, na.rm = TRUE
      )),
      "Nddagger" = round(
        sum(object@tablemortalitydam$potential_nb_killed, na.rm = TRUE)
      ),
      "mean_tau" = round(mean(
        object@tablemortalitydam$"mort_rate", na.rm = TRUE
      ), 3),
      "N" = ifelse(species == "eel", 
                   round(sum(object@data$nsilver, na.rm = TRUE)),
                   round(sum(object@data$prod_mod_actu, na.rm = TRUE))),
      "T_dagger" = 100 * round(
        sum(nb_mort, na.rm = TRUE) /
          ifelse(species == "eel",
                 sum(object@data$nsilver, na.rm = TRUE),
                 sum(object@data$prod_mod_actu, na.rm = TRUE)),
        3
      ),
      "Ndown" = round(100 * nb_downstream_bassin / 
                        ifelse(species == "eel",
                               nsilver,
                               prod_mod_actu), 0)
    )
    
    save(list_sauv,
         file = str_c(ddatawd, "/list_sauv", paste(unique(object@data$emu[object@data$seaidsegment %in% seaidsegment]),collapse="_"), "_", species, ".Rdata"))
    
    return(object)
  }
)

# MAP METHOD ------------------------------------------------------

#' map method for BaseEdaRiosRiversegmentsDamTurb
#' @param object An object of class BaseEdaRiosRiversegmentsDamTurb
#' @param species eel or sat
#' @param bv The basin. By default='lb' used to create the name of the images, or to save the layers 
#' hpp_layer, bv_layer, mortouvrage_layer in ddatawd.
#' @param seaidsegment The seaidsegment of the basin, default NULL, the function will then use
#' all seaidsegment in the object.
#' @param label additional label to create different when saving the data (mortouvrage_layer) or saving the images
#' @param ouv_id if output = hpp one identifier of dam
#' @param zoom Coefficient google to get maps
#' @param output One or several of  c("hpp", "segment", "nb",  "hpp_mort")
#' @param printlogo should you print the logo
#' @param loclogo the location (in coordinates 0 1 ) of the logo default c(0.15, 0.9) (used if printlogo =TRUE)
#' @param pathlogo the path to the logo file (used if printlogo =TRUE)
#' @param locnb  c(0.8, 0.6) legend postion for hhp_mort
#' @param locsumnb c(0.6, 0.90) location of the text showing sum of nb killet
#' @param locsumtx c(0.6, 0.90) location of the text for the basin level mortality rate
#' @param mycut A vector to cut the productions (smolt, silver eel) by, will be calculated if NULL, but if too many zero you will get a stop
#' asking to provide manual values
#' @param width Default 7 width of the device in inches
#' @param height Default7, height of the device in inches
#' @param res Default 300, resolution of the device in inches
#' @param  tolerance = Default NA, the tolerance passsed to postgres simplify to simplify the geometry.
#' @param write_png= TRUE Use FALSE if you don't write a png  
#' @param reload = FALSE use true to load the shpfiles again
#' @retun A list of gggplot according to choice
#' @author Cedric Briand \email{cedric.briand@@eaux-et-vilaine.bzh}}
#'
#' object<-turb_rios; seaidsegment <- "FR214925" ;bv="loire";
#' ouv_id = '03a1fe52-6615-4409-b9aa-7f954612e3be'; ouv_id ='ROE38115'
#' zoom=8;				loclogo=c(0.15,0.9);
#' locnb=c(0.8,0.6);locsumnb=c(0.6,0.90);locsumtx=c(0.8,0.90);
#' output=c("hpp", "rate", "nb",  "hpp_mort")
setMethod(
  "map",
  signature = signature("BaseEdaRiosRiversegmentsDamTurb"),
  definition = function(object,
                        species = "eel",
                        bv = "lb",
                        seaidsegment = NULL,
                        label = "",
                        ouv_id = NULL,
                        zoom = 8,
                        output = c("hpp", "rate", "nb",  "hpp_mort"), 
                        printlogo = FALSE,
                        loclogo = c(0.15, 0.9),
                        pathlogo = file.path(imgwd, "logoSUDOANG.png"),
                        locnb = c(0.8, 0.6), 
                        locsumnb = c(0.6, 0.90),
                        locsumtx = c(0.6, 0.90),
                        mycut = NULL,
                        width = 7,
                        height = 7,
                        res = 300,
                        tolerance = NA,
                        write_png = TRUE,
                        reload = FALSE) {
    load_library("glue")
    load_library("ggimage")
    load_library("ggrepel")
    
    # 1 - Initialize dataset return list and prepare for graph
    # 1.1 - get maps and merge with data -----------------
    output <- match.arg(output, several.ok = TRUE)
    
    if (!all(output %in% c("hpp", "rate", "nb",  "hpp_mort")))
      stop(
        paste0(
          "output '",
          output[!output %in% c("hpp", "rate", "nb",  "hpp_mort")],
          "' not allowed, should be one of 'hpp', 'rate', 'nb',  'hpp_mort'"
        )
      )
    
    ret <- list()

    
    con <- DBI::dbConnect(
      drv = RPostgres::Postgres(),
      host = getOption("eda.host"),
      dbname = getOption("eda.dbname"),
      user = getOption("eda.user"),
      port = getOption("eda.port"),
      password = getOption("eda.password")
    )
    on.exit(dbDisconnect(con))
    
    if (!file.exists(str_c(ddatawd, "bv_layer_", bv, ".Rdata")) | reload) {
      if (is.null(seaidsegment)) {
        query <- seaidsegment = unique(object@data$seaidsegment)
      }
      if (is.na(tolerance)) {
        query <- glue_sql(
          "SELECT idsegment, geom FROM dbeel_rivers.rn_rna
					WHERE seaidsegment IN ({seaidsegment*})",
          .con = con
        )
      } else {
        query <-
          glue_sql(
            "SELECT idsegment, st_simplify(geom, {tolerance}) as geom FROM dbeel_rivers.rn_rna
					WHERE seaidsegment IN ({seaidsegment*})",
            .con = con
          )
      }
      cat("Querying rn_rna for bv", bv, "\n")
      
      bv_layer <-  read_sf(con, query = query)
      bv_layer <- st_transform(bv_layer, 4326)
      save(bv_layer, file = str_c(ddatawd, "bv_layer_", bv, ".Rdata"))
    } else {
      load(file = str_c(ddatawd, "bv_layer_", bv, ".Rdata"))
    }
    
    if (!(nrow(bv_layer) == nrow(object@data))) warning("nrow(bv_layer) !=nrow(object@data")
    
    
    bv_layer <- inner_join(bv_layer, object@data, by = "idsegment")
    bv_layer$mort_rate_all <- bv_layer$mort_rate
    # by putting zero to NA we reduce average mortality
    bv_layer$mort_rate_all[is.na(bv_layer$mort_rate_all)] <- 0
    
    if (species == "eel") {
      nb_bassin <- round(sum(bv_layer$nsilver, na.rm = TRUE))
    } else {
      nb_bassin <- round(sum(bv_layer$prod_mod_actu, na.rm = TRUE))
    }
    
    if (species == "eel") {
      nb_aval_bassin <-
        sum(bv_layer$nsilver[is.na(bv_layer$nb_mort)], na.rm = TRUE)
    } else {
      sum(bv_layer$prod_mod_actu[is.na(bv_layer$nb_mort)], na.rm = TRUE)
    }
    
    if (!file.exists(str_c(ddatawd, "hpp_layer_", bv, ".Rdata")) | reload) {
      query <-
        glue_sql("SELECT ob_id,st_transform(the_geom, 4326) as the_geom FROM ",
                 object@joinschema,
                 ".view_dbeel_hpp ",
                 .con = con)
      hpp_layer <- read_sf(con, query = query)
      #hpp_layer <- st_transform(hpp_layer, 4326)
      hpp_layer <-
        inner_join(hpp_layer, object@tablehppdbeel, by = "ob_id")
      save(hpp_layer, file = str_c(ddatawd, "hpp_layer_",bv,".Rdata"))
    } else {
      load(file = str_c(ddatawd, "hpp_layer_",bv,".Rdata"))
    }
    if (!file.exists(str_c(ddatawd, paste0("mortouvrage_layer_",
                                           bv, 
                                           "_",
                                           label,
                                           "_", 
                                           species,
                                           ".Rdata"))) | reload) {
      mortouvrage_layer <-
        inner_join(hpp_layer,
                   select(object@tablemortalitydam,
                          -any_of(names(hpp_layer)[!names(hpp_layer) %in% c("op_id" = "op_id_pere")])),
                   by = c("op_id" = "op_id_pere"))
      save(mortouvrage_layer, 
           file = str_c(ddatawd, paste0("mortouvrage_layer_",bv,"_",label,"_",species,".Rdata")))
    } else {
      load(file = str_c(ddatawd, paste0("mortouvrage_layer_",bv,"_",label,"_",species,".Rdata")))
    }
    
    if (any(duplicated(hpp_layer$op_id))) stop("duplicated op_id in hpp_layer")
    if (any(duplicated(mortouvrage_layer$op_id))) stop("duplicated op_id in mortouvrage_layer")
    # 1.2 - Bounding box -----------------------------
    
    bb <- st_bbox(bv_layer)
    names(bb) <- c("left", "bottom", "right", "top")
    location <- bb
    rangex <- bb[3] - bb[1]
    rangey <- bb[4] - bb[2]
    
    # 1.3 - Background -------------------------------
    
    # if (!file.exists(str_c(ddatawd, "fond", bv, ".Rdata"))|reload) {
    #   # zoom is a parameter of the method. Will first load the data and then use Rdata
    # 
    #   fond <-  get_tiles(x= bv_layer,   
    #           zoom = zoom,
    #           crop=TRUE)
    #   save(fond, file = str_c(ddatawd, "fond", bv, ".Rdata"))
    # } else
    #   load(file = str_c(ddatawd, "fond", bv, ".Rdata"))
    
    
    # 1.4 - Image ---------------------------------------
    if (printlogo) {
      dfimage <-
        tibble(
          x = bb[1] + loclogo[1] * rangex,
          y = bb[2] + loclogo[2] * rangey,
          image = pathlogo
        )
    }

    cat("data loaded \n")
    
    # 2 - Output per output type
    
    # 2.1 - Detailed hydropower graph (hpp) ------------------------------------
    

    if ("hpp" %in% output) {
      if (is.null(ouv_id))
        stop("please select one dam \n")
      if (nchar(ouv_id) == 36) {
        op_id. <- ouv_id
      } else {
        op_id. <-
          object@tablehppdbeel$op_id[object@tablehppdbeel$id_original == ouv_id]
      }
      which_hpp <- which(hpp_layer$op_id == op_id.)
      which_tablemortalitydam <-
        which(mortouvrage_layer$op_id == op_id.)
      if (length(which_hpp) == 0 &
          length(which_tablemortalitydam) == 0)
        stop(paste("ouv_id", ouv_id, " not in the object@tablehppdbeel"))
      
      # plot the upstream segments from the dam
      
      idsegment_upstream <- object@dam_rn_dwn %>%
        filter(op_id == op_id.) %>% pull(idsegmentsource)
      
      upstream_layer <-
        bv_layer[bv_layer$idsegment %in% idsegment_upstream,]
      if (species == "eel"){
        n_fish_upstream <- sum(upstream_layer$nsilver, na.rm = TRUE)
      } else {
        n_fish_upstream <- sum(upstream_layer$prod_mod_actu, na.rm = TRUE)
      }
      perc <- round(n_fish_upstream / nb_bassin, 3)
      
      if (length(which_hpp) != 0) {
        cat("No calculation of mortality available for this dam")
        damc <- hpp_layer[which_hpp,]
      } else {
        damc <- mortouvrage_layer[which_tablemortalitydam,]
      }
      damc$x <- st_coordinates(damc)[1, "X"]
      damc$y <- st_coordinates(damc)[1, "Y"]
      damc$label = str_c("N=", round(n_fish_upstream), "(", perc * 100, "%)")
      sf::st_geometry(damc) <- NULL
      cat("plotting hpp \n")
      g <- ggplot(bv_layer) +
        geom_sf(col = "grey") +
        geom_sf(data = upstream_layer,
                col = "blue",
                size = 1.2) +
        geom_sf(data = hpp_layer,
                col = "black",
                size = 0.8) +
        geom_sf(data = hpp_layer[which_hpp,],
                col = "red",
                size = 2) +
        geom_label_repel(
          data = damc,
          aes(x = x, y = y, label = label),
          col = "deepskyblue3",
          nudge_x = rangex / 10,
          nudge_y = rangey / 10
        ) +            
        theme_nothing() +
        theme(
          axis.line = element_blank(),
          axis.text = element_blank(),
          axis.ticks = element_blank(),
          plot.margin = unit(c(0, 0, -1, -1), 'lines')
        ) +
        ggtitle(paste(damc$hpp_name, damc$hpp_id_original)) +
        xlab('') +
        ylab('')
      if (printlogo) {
        g <- g + 
          geom_image(aes(x = x, y = y, image = image),
                     data = dfimage,
                     size = 0.2) 
        
      }
      
      ret[["hpp"]] <- g
      if (write_png){ 
        cat("write png \n")
        png(
          filename = str_c(imgwd, "map_hpp_", damc$hpp_id_original, bv, "_", label,"_",species, ".png"),
          width = width,
          height = height,
          units = "in",
          res = res
        )
        print(g)
        dev.off()
        cat(
          "image",
          str_c(imgwd, "map_hpp_", damc$hpp_id_original, bv, "_", label,"_",species, ".png"),
          "created \n"
        )
      }
    }
    # 2.2 Mortality rates graph (rates) --------------------------------------------
    
    # to quickly adjust the graph (not a parm)
    number_of_classes <- 5
    breaks <- classInt::classIntervals(
      bv_layer$mort_rate[!is.na(bv_layer$mort_rate)],
      n = number_of_classes,
      style = "pretty"
    )
    
    namesbreaks <- levels(breaks)
    
    bv_layer$fmort_rate <- cut(
      bv_layer$mort_rate,
      breaks = breaks$brks,
      include.lowest = TRUE
    )
   
    namebreaks <- c(namesbreaks, "NA")
    if ("rate" %in% output) {
      g <- ggplot() +
        geom_sf(
          data = bv_layer,
          aes(colour = fmort_rate),
          alpha = 0.6,
          inherit.aes = FALSE,
          lwd = 1.5
        ) +
        
        geom_sf(
          data = mortouvrage_layer,
          aes(
            fill = hpp_source,
            size = mort_rate,
            shape = mode
          ),
          pch = 21,
          inherit.aes = FALSE
        ) +
        scale_colour_manual(name = expression(tau[zeta]),
                            values = gplots::rich.colors(number_of_classes),
                            na.value = "grey80") +
        scale_fill_manual("source", values = c("ICE" = "cyan", "ROE" = "white")) +
        scale_size_continuous(name = expression(bar(tau)), range = c(1.5, 6)) +
        scale_shape_manual("mode", values = c(21, 24)) +
        annotate(
          "text",
          x = bb[1] + 0.85 * (bb[3] - bb[1]),
          y = bb[2] + 0.98 * (bb[4] - bb[2]),
          label =
            str_c("Basin mortality = ",
                  100 * round(
                    sum(bv_layer$"nb_mort", na.rm = TRUE) / ifelse(species=="eel",
                                                                   sum(bv_layer$nsilver, na.rm = TRUE),
                                                                   sum(bv_layer$prod_mod_actu, na.rm = TRUE)),3),
                  "%"),
          color = "white",
          size = 4
        ) +
        annotate(
          "text",
          col = "white",
          x = bb[1] + 0.5 + locsumtx[1] * rangex,
          y = bb[2] + (locsumtx[2] + 0.02) * rangey,
          label = str_c("paste(Segment~mort~rate~bar(tau[zeta])==",
                        round(mean(
                          bv_layer[["mort_rate_all"]], na.rm = TRUE
                        ), 3),")"),
          size = 4,
          hjust = 0,
          parse = TRUE
        ) +
        annotate(
          "text",
          col = "white",
          x = bb[1] + 2.5 + locsumtx[1] * rangex,
          y = bb[2] + (locsumtx[2] - 0.03) * rangey,
          label = str_c("Dam~mort~rate~bar(bar(tau))==",
                        round(
                          mean(mortouvrage_layer$mort_rate, na.rm = TRUE), 3
                        )),
          size = 4,
          # hjust = 0,
          parse = TRUE
        )  +
        xlab('') +
        ylab('') +
        theme_nothing()
      if (printlogo){
        g <- g + 
          geom_image(aes(x = x, y = y, image = image),
                     data = dfimage,
                     size = 0.2) 
        
      }
      if (write_png){ 
        cat("writing png \n")
        png(
          filename = str_c(imgwd, "map_tx_mort_", bv, "_", label,"_",species, ".png"),
          width = width,
          height = height,
          units = "in",
          res = res
        )
        print(g)
        dev.off()
        cat("image",
            str_c(imgwd, "map_tx_mort_", bv, "_", label,"_",species, ".png"),
            "created \n")
      }
      ret[["rate"]] <- g
    }
    
    
    # 2.3 Number killed graph (nb) :  --------------------------------------------------
    
    if ("nb" %in% output) {
  
      number_of_classes <- 5
      breaks <- classInt::classIntervals(
        bv_layer$nb_mort[!is.na(bv_layer$nb_mort)],
        n = number_of_classes,
        style = "kmeans"
      )
      
      namesbreaks <- levels(breaks)
      
      bv_layer$fnb_mort <- cut(
        bv_layer$nb_mort,
        breaks = breaks$brks,
        include.lowest = TRUE
      )
    
      g <- ggplot(bv_layer) +
        geom_sf(aes(colour = fnb_mort), 
                alpha = 0.6,
                inherit.aes = FALSE,
                lwd = 1.5) +
        geom_sf(data = hpp_layer, 
                aes(fill = hpp_source),
                pch = 21,
                inherit.aes = FALSE) +
        scale_colour_manual(name = "Number of dead fish",
                             values = c("#3B4CC0", "#6DAEDB", "#ffe900", "#FDAE61", "#B40426"),
                            na.value = "grey80") +
        scale_fill_manual("source", values = c("ICE" = "cyan", "ROE" = "white")) +
        theme_nothing()+
        xlab('') +
        ylab('') +
        ggtitle(str_c("Basin mortality N= ", round(sum(
          bv_layer$"nb_mort", na.rm = TRUE
        ))))
      if (printlogo){
        g <- g + 
          geom_image(aes(x = x, y = y, image = image),
                     data = dfimage,
                     size = 0.2) 
        
      }
      if (write_png){   
        cat("writing png \n")
        png(
          filename = str_c(imgwd, "map_nb_mort_", bv, "_", label,"_",species, ".png"),
          width = width,
          height = height,
          units = "in",
          res = res
        )
        print(g)
        dev.off()
        cat("image",
            str_c(imgwd, "map_nb_mort_", bv, label,"_",species, ".png"),
            "created\n")
      }
      ret[["nb"]] <- g
    }
    
    # 2.4 Number killed per dam (hpp_mort):  --------------------------------------------------
    

    if ("hpp_mort" %in% output) {
      
      #mortouvrage_layer$potential_nb_killed[is.na(mortouvrage_layer$potential_nb_killed)] <- 0
      #mortouvrage_layer$net_nb_killed[is.na(mortouvrage_layer$net_nb_killed)] <- 0
      mortouvrage_layer <-
        mortouvrage_layer[rev(
          order(
            mortouvrage_layer$net_nb_killed,
            mortouvrage_layer$potential_nb_killed,
            na.last = FALSE
          )
        ),]
      mortouvrage_layer$num <- NA
      if (sum(mortouvrage_layer$potential_nb_killed > 0, na.rm = TRUE)  >
          10) {
        mortouvrage_layer$num[1:10] <- 1:10
        mortouvrage_layer$num[mortouvrage_layer$potential_nb_killed == 0 &
                                !is.na(mortouvrage_layer$potential_nb_killed)] <-  NA
      } else
        # in that case the number to write is less than 10
      {
        mortouvrage_layer$num <- 1:length(mortouvrage_layer$num)
        # set NA to non positive numbers
        mortouvrage_layer$num[mortouvrage_layer$potential_nb_killed == 0 &
                                !is.na(mortouvrage_layer$potential_nb_killed)] <-
          NA
      }
      
      #assign("mortouvrage_layer", mortouvrage_layer, envir = .GlobalEnv)
      #cat(
      #  "Assigning dam mortality to the main environment, type `mortouvrage_layer` and saving it to get it  \n"
      #)
      # save again with num column (for tables)
      #save(mortouvrage_layer, file = str_c(ddatawd, paste0("mortouvrage_layer_",species, label, ".Rdata")))
      #bv_layer$mort_rate <- 100 * bv_layer$mort_rate
      #				mortouvrage_layer$num2 <- 1:nrow(mortouvrage_layer)
      #				mortouvrage_layer$num2[!is.na(mortouvrage_layer$potential_nb_killed)&mortouvrage_layer$potential_nb_killed==0] <- NA
      
      killed <- round(sum(bv_layer[["nb_mort"]], na.rm = TRUE))
      killed <-
        str_c("Nb killed = ",
              format(killed, big.mark = " "),
              " = ",
              100 * round(sum(killed, na.rm = TRUE) / ifelse(species=="eel",
                                                             sum(bv_layer[["nsilver"]], na.rm = TRUE),
                                                             sum(bv_layer[["prod_mod_actu"]], na.rm = TRUE)), 3),
              "%")
      
      # cutting the dataset
      if (species == "eel") nvar = "nsilver" else nvar="prod_mod_actu"
      if (is.null(mycut)) {
        
        
        mycut <-
          round(quantile(bv_layer[[nvar]], c(0, 0.2, 0.4, 0.6, 0.8, 1), na.rm = TRUE), 1)
        
        if (any(duplicated(mycut))) stop(sprintf("Values for quantile(bv_layer[,nvar], c(0, 0.2, 0.4, 0.6, 0.8, 1) %s are repeated, where nvar = nsilver or prod_mod_actu, please 
                        provide manual values for my cut", paste(mycut,collapse=",")))
        bv_layer$quant <- cut(bv_layer[[nvar]],  mycut)
        levels(bv_layer$quant) <-
          c("0-20", "20-40", "40-60", "60-80", "80-100")
        lev <- format(mycut, scientific = TRUE, digits = 2)
        nameslev <- c("percentiles", str_c(names(lev), "=", lev))
      } else {
        bv_layer$quant <- cut(bv_layer[[nvar]], mycut)
        levels(bv_layer$quant) <-
          str_c(mycut[1:(length(mycut) - 1)], "-",
                mycut[2:length(mycut)])
        nameslev <- ""
      }
      
      g <- ggplot()	+
        geom_sf(
          col = "white",
          data = bv_layer,
          lwd = 0.1,
          alpha = 1,
          inherit.aes = FALSE
        ) +
        geom_sf(
          aes(col = quant),
          data = bv_layer,
          lwd = 0.2,
          inherit.aes = FALSE
        ) +
        scale_colour_brewer(name = expression(n[i]), palette = "YlOrRd") +
        geom_sf(
          aes(size = potential_nb_killed),
          data = mortouvrage_layer[mortouvrage_layer$potential_nb_killed ==
                                     0 &
                                     mortouvrage_layer$mode == "calculated", ],
          col = "chartreuse",
          alpha = 0.7,
          inherit.aes = FALSE
        ) +
        geom_sf(
          data = mortouvrage_layer[mortouvrage_layer$mode == "unknown", ],
          col = "paleturquoise",
          alpha = 0.7,
          inherit.aes = FALSE
        ) +
        geom_sf(
          aes(size = potential_nb_killed),
          data = mortouvrage_layer[mortouvrage_layer$mode == "inputted", ],
          col = "lightpink",
          alpha = 0.7,
          inherit.aes = FALSE,
          show.legend = FALSE
        ) +
        geom_sf(
          aes(size = net_nb_killed),
          data = mortouvrage_layer[mortouvrage_layer$mode == "inputted", ],
          col = "maroon",
          alpha = 0.8,
          inherit.aes = FALSE,
          show.legend = FALSE
        ) +
        geom_sf(
          aes(size = potential_nb_killed),
          data = mortouvrage_layer[mortouvrage_layer$potential_nb_killed !=
                                     0 &
                                     mortouvrage_layer$mode == "calculated", ],
          col = "skyblue",
          alpha = 0.7,
          inherit.aes = FALSE
        ) +
        geom_sf(
          aes(size = net_nb_killed),
          data = mortouvrage_layer[mortouvrage_layer$potential_nb_killed !=
                                     0 &
                                     mortouvrage_layer$mode == "calculated",],
          col = "navy",
          alpha = 0.7,
          inherit.aes = FALSE
        ) +
        scale_size_continuous(name = expression(N["\u2021"] &
                                                  N["\u2020"]),
                              range = c(3, 10)) +
        geom_sf_text(
          aes(label = num),
          col = "white",
          data = mortouvrage_layer,
          size = 3,
          #nudge_y=rangex/300, nudge_x=rangey/300 ,
          fontface = 2 ,
          inherit.aes = FALSE
        ) +
        #						annotate("text", x=rep(xlegend, length(nameslev)),
        #								y=seq(from=ylegend, to=ylegendlow, length.out=length(nameslev)),
        #								label=nameslev,
        #								col="white", hjust=0, size=3)+
        annotate(
          "text",
          x = bb[1] + locsumnb[1] * rangex,
          y = bb[2] + locsumnb[2] * rangey,
          label = killed,
          size = 3,
          col = "white"
        ) +
        theme_nothing() +
        theme(
          axis.line = element_blank(),
          axis.text = element_blank(),
          axis.ticks = element_blank(),
          plot.margin = unit(c(0, 0, -1, -1), 'lines'),
          plot.background = element_rect(fill = "#333333", colour = NA),
          panel.background = element_rect(fill = "#333333", colour = NA),
          legend.key = element_rect(colour = NA, fill = 'grey20'),
          legend.background = element_rect(fill = "#333333"),
          legend.box.background = element_rect(fill = "#333333", colour = NA),
          legend.position = locnb,
          legend.text = element_text(size = 10, colour = 'white'),
          legend.title = element_text(
            size = 10,
            face = "bold",
            hjust = 0,
            colour = 'white'
          ),
          legend.box = 'horizontal'
        )
      if (printlogo){
        g <- g + 
          geom_image(aes(x = x, y = y, image = image),
                     data = dfimage,
                     size = 0.2) 
        
      }
      if (write_png) {
        cat("writing png \n")
        png(
          filename = str_c(imgwd, "map_hpp_mort", bv, label,"_",species, ".png"),
          width = width,
          height = height,
          units = "in",
          res = res
        ) # il faut width/res=8 a 10
        print(g)
        dev.off()
        cat("image",
            str_c(imgwd, "map_hpp_mort", bv, label,"_",species, ".png"),
            "created \n")
      }
      ret[["hpp_mort"]] <- g
      
      
    }
    return(ret)
    
  }
)



# SMOLT_MORTALITY_SIZE FUNCITON --------------------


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
#' @param formulef = type of formulat to apply for Francis turbines "Larinier_Dartiguelongue_1989" (LD1989) or "Bosc_Larinier_2000" (BL2000) or 'Tomanova_2023_UDL' or 'Tomanova_2023_QHL', Default: 'Tomanova_2023_QHL'
#' @param turb_id The identifier of the turbine default 1
#' @returns A percentage
#' @author Cédric Briand, Mathilde Labedan, Marion Legrand, Laetitia Legurun, Jules Oliviero, Lea Patau.
#' @example
#' #' \dontrun{
#' if(interactive()){
#'smolt_mortality_size(Dr=2.4, nbblade=4, typ="Kaplan", H=3.75, N=140, Q=24,size=0.18, formulek = "Larinier_Travade_2002") # 10.11
#'smolt_mortality_size(Dr=2.4, nbblade=4, typ="Kaplan", H=3.75, N=140, Q=24,size=0.18, formulek = "Bosc_Larinier_2000") # 5.11
#' Poutes
#'smolt_mortality_size(Dr=1.15, nbblade=4, typ="Francis", H=61.5, N=428, Q=14,size=.162, formulef = "Tomanova_2023_QHL") # 44
#'smolt_mortality_size(Dr=1.15, nbblade=4, typ="Francis", H=61.5, N=428, Q=14,size=.162, formulef = "Tomanova_2023_UDL") # 42
#'smolt_mortality_size(Dr=1.15, nbblade=4, typ="Francis", H=61.5, N=428, Q=14,size=.162, formulef = "Larinier_Dartiguelongue_1989") # 39
#'smolt_mortality_size(Dr=1.15, nbblade=4, typ="Francis", H=61.5, N=428, Q=14,size=.162, formulef = "Bosc_Larinier_2000") # 39
#' Mauzac
#'smolt_mortality_size(Dr=4.45, nbblade=4, typ="Francis", H=5, N=55, Q=60,size=.195, formulef = "Tomanova_2023_UDL") # 48.5
#'smolt_mortality_size(Dr=4.45, nbblade=4, typ="Francis", H=5, N=55, Q=60,size=.195, formulef = "Tomanova_2023_QHL")
#'smolt_mortality_size(Dr=1.5, nbblade=9, typ="Francis", H=4.4, N=122, Q=5.5,size=0.18, formulef = "Bosc_Larinier_2000") # 11.00
#'smolt_mortality_size(Dr=1.5, nbblade=9, typ="Francis", H=4.4, N=122, Q=5.5,size=0.18, formulef = "Bosc_Larinier_2000") # 11.00

#' }
#' @rdname formule_smolts_size
#' @export
smolt_mortality_size <- function(
    size,
    Dr,
    nbblade,
    H,
    N,
    Q,
    typ = c("Kaplan", "Francis", "Pelton", "Ichtyocompatible", "Wheel"),
    formulek = "Larinier_Travade_2002",
    formulef = "Tomanova_2023_QHL",
    turb_id =1)	{
  typ[is.na(typ)] <- "NA"
  if (!all(typ %in% c("Kaplan", "Francis", "Pelton", "Ichtyocompatible", "Wheel")))
    warning(
      sprintf(
        "typ %s not processed, should be one of Kaplan, Francis, Pelton, Ichtyocompatible, Wheel",
        unique(typ[!typ %in% c("Kaplan", "Francis", "Pelton", "Ichtyocompatible", "Wheel")])
      )
    )
  M <- vector()
  indexk <-
    typ == "Kaplan" & !is.na(Dr) & !is.na(nbblade) & !is.na(typ)
  indexf <-
    typ == "Francis" &
    !is.na(H) & !is.na(Dr) & !is.na(N) & !is.na(typ)
  indexf1 <-
    typ == "Francis" & !is.na(Dr) & !is.na(N) & !is.na(typ) # UDL
  indexf2 <-
    typ == "Francis" & !is.na(H) & !is.na(Dr) & !is.na(typ) # QHL
  indexp <- typ == "Pelton" & !is.na(typ)
  indexi <- typ == "Ichtyocompatible" & !is.na(typ)
  indexw <- typ == "Wheel" & !is.na(typ)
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
      pmin(100,
           -13.85 + 45.38 * (size / Dr[indexk] * H[indexk] ^ 0.5) ^ 1.442 + 6.953 * nbblade[indexk] ^
             0.608)
  }
  
  diamfrancis <- Dr[indexf]
  if (formulef == "Larinier_Dartiguelongue_1989") {
    # The calculation if done at mid blade (see Larinier and Dartiguelongue 1989,Briand et al., 2015)
    Dr0.5 <- vector()
    Dr0.5[indexf] <-
      Dr[indexf] - Q[indexf] / (7.82 * Dr[indexf] * sqrt(H[indexf]))
    Dr0.5francis <- Dr0.5[indexf]
    Dr0.5[indexf] <- pmax(Dr[indexf] / 2, Dr0.5[indexf])
    Dr0.5franciscor <- Dr0.5[indexf]
    francis_Dr_list <<- list(Dr0.5, Dr0.5francis, Dr0.5franciscor)
    if (sum(is.na(Q[indexf])) > 0)
      cat("Attention you loose data by calculating mi-aube diameter (missing Q)")
    M[indexf] <-
      100 * sin((pi / 180) * pmin(90, 6.54 + 0.218 * H[indexf] + 118 * size -
                                    3.88 * Dr0.5[indexf] + 0.0078 * N[indexf])) ^ 2
  } else if (formulef == "Bosc_Larinier_2000") {
    M[indexf] <-
      100 * sin((pi / 180) * pmin(90,-17.98 + 45.62 *  H[indexf] ^ 0.181 * Dr[indexf] ^
                                    -0.207 * size ^ 0.224)) ^ 2
  } else if (formulef == "Tomanova_2023_UDL") {
    U <- vector()
    U[indexf1] = pi * Dr[indexf1] * N[indexf1] / 60
    M[indexf1] <-
      pmax(0,
           size * 1000 * (-4.714 * 10 ^ -4 * Dr[indexf1] + 1.035 * 10 ^ -4 * U[indexf1]) + 7.841 * 10 ^
             -2)
  } else if (formulef == "Tomanova_2023_QHL") {
    M[indexf2] <-
      pmax(0,
           size * 1000 * (-2.522 * 10 ^ -4 * sqrt(Q[indexf2]) + 7.762 * 10 ^ -4 * log(H[indexf2])) + 8.382 * 10 ^
             -2)
  } else {
    stop(
      "formulef should be one of Larinier_Dartiguelongue_1989, Bosc_Larinier_2000, Tomanova_2023_UDL, Tomanova_2023_QHL"
    )
  }
  M[indexp] <- 100
  M[indexi] <- 0
  M[indexw] <- 0
  return(M)
}

# SMOLT_MORTALITY_ALLSIZE FUNCTION -------------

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
#' @author Cdric Briand, Mathilde Labedan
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
    if (!all(size_table$turb_id==list(...)$turb_id)) stop("The order of turb_id in size table 
                                              is not corresponding to turb_id passed to the function ")
    size_table <- size_table[,-match("turb_id", colnames(size_table))]    
    if (!all(round(rowSums(size_table))==1|
             is.na(round(rowSums(size_table))))) stop ("The sum of all rows in size table for salmon should be 1")
    # apply the  mortality size to each size class center  
    if (ncol(size_table) != length(middle_class))
      stop("the number of column of size_table and the length of middle_class have to match")
    mortality_table <-
      mapply(smolt_mortality_size,
             size = middle_class,
             MoreArgs = list(...))
    # remove the identifyer used to check
    
    
    if (return_type == "vector") {
      return(as.numeric(round(
        rowSums(mortality_table * size_table ), 2
      )))
    } else {
      return(round(mortality_table, 2))
    }
  }


#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
# Mortalite anguille par type de turbine
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
# Il faut recalculer les formules pour les Francis et les Kaplan avec les nouvelles valeurs de dbits


# EEL_MORTALITY_SIZE FUNCTION -----------------------------------------------------------------------------------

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
#' @param turb_id The identifier of the turbine default 1
#' @return A vector of mortalities
#' @examples
#' \dontrun{
#' if(interactive()){
#eel_mortality_size(Dr=1.78,Q=8,N=117,H=3,QND="QND",size=0.70, typ="Francis") #21.49
#eel_mortality_size(Dr=1.3,Q=5.2,N=205,H=3,QND="QND",size=0.70, typ="Kaplan") #70.35
#eel_mortality_size(Dr=1.78,Q=8,N=117,H=3,QND="QND",size=0.70, typ="Francis")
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
                               typ = c("Kaplan", "Francis", "Pelton", "Ichtyocompatible", "Wheel"),
                               turb_id =1)
{
  # --- 1- Initial tests -----------------------------------------
  
  typ[is.na(typ)] <- "NA"
  if (!all(typ %in% c("Kaplan", "Francis", "Pelton", "Ichtyocompatible", "Wheel")))
    warning(
      sprintf(
        "typ %s not processed, should be one of Kaplan, Francis, Pelton, Ichtyocompatible, Wheel",
        unique(typ[!typ %in% c("Kaplan", "Francis", "Pelton", "Ichtyocompatible", "Wheel")])
      )
    )
  QND[is.na(QND)] <- "NA"
  if (!all(QND %in% c("QND", "QN", "ND", "NA"))) {
    warning(sprintf(
      "QND %s not processed, should be one of 'QND','QN','ND'",
      unique(QND[!QND %in% c("QND", "QN", "ND")])
    ))
  }
  if (size > 1)
    warning("Size >1 : size should be provided in meter")
  # 2- Check types -----------------------------------------
  M <- rep(NA, length(typ))
  indexk <- typ == "Kaplan" & !is.na(typ)
  indexf <- typ == "Francis" & !is.na(typ)
  indexp <- typ == "Pelton" & !is.na(typ)
  indexi <- typ == "Ichtyocompatible" & !is.na(typ)
  indexw <- typ == "Wheel" & !is.na(typ)
  # 2.1 - Kaplan ------------------------------------------------
  idxQND  <-  QND == "QND"
  idxQN  <-  QND == "QN"
  idxND  <-  QND == "ND"
  if (sum(indexk & idxQND) > 0)
    M[indexk &
        idxQND] <-
    pmin(100, 12.42 * size ^ 1.36 * Q[indexk &
                                        idxQND] ^ -0.22 * Dr[indexk &
                                                               idxQND] ^ -0.10 * N[indexk &
                                                                                     idxQND] ^ 0.49)
  if (sum(indexk & idxQN) > 0)
    M[indexk &
        idxQN] <-
    pmin(100, 6.59 * size ^ 1.63 * Q[indexk &
                                       idxQN] ^ -0.24 * N[indexk &
                                                            idxQN] ^ 0.63)
  if (sum(indexk & idxND) > 0)
    M[indexk &
        idxND] <-
    pmin(100, 4.67 * size ^ 1.53 * Dr[indexk &
                                        idxND] ^ -0.48 * N[indexk &
                                                             idxND] ^ 0.6)
  # 2.2 - Francis -----------------------------------------------
  M[indexf]  <-
    100 * sin((pi / 180) * pmin(90,-17.98 + 45.62 *  H[indexf] ^ 0.181 * Dr[indexf] ^
                                  -0.207 * size ^ 0.224)) ^ 2
  # 2.3 - Pelton --------------------------------------------------
  M[indexp] <- 100
  # 2.4 - ichtyocompatible ----------------------------------------
  M[indexi] <- 0
  # 2.5 - Wheel ----------------------------------------  
  M[indexw] <- 0
  return(M)
}

# EEL_MORTALITY_ALLSIZE FUNCTION -----------------------------------------------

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
#' @author Cdric Briand, Mathilde Labedan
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
    if (!all(size_table$turb_id==list(...)$turb_id)) stop("The order of turb_id in size table for eel 
                                              is not corresponding to turb_id passed to the function ")
    size_table <- size_table[,-match("turb_id", colnames(size_table))]    
    if (!all(round(rowSums(size_table))==1|
             is.na(round(rowSums(size_table))))) stop ("The sum of all rows in size table for eel should be 1")
    if (ncol(size_table) != length(middle_class))
      stop("the number of column of size_table and the length of middle_class have to match")
    # apply the  mortality size to each size class center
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

# PROP_TURB FUNCTION -----------------------------------------------------------

#' prop_turb
#' @description	Returns a matrix with the ratio of flow passing through the turbines (One line = a dam, One column a percentage of flow passing in the turbines)
#' @param Qi matrix of flow (one line per dam and one column per flow
#' @param Qequipment: vector of equipment flow (one per dam)
#' @param Qmodule: vector of modules (one per dam)
#' @param Prop_preserve vector of preserved flow (min mandatory free flow) (in % of module) e.g. 0.1,0.1,0.1, the flow that the hpp is not authorized to use.
#' @return Qturb/Q A matrix with the ratio of flows
#' @author Cedric Briand, original code Hilaire Drouineau, Patrick Lambert, Celine Jouanin
prop_turb <- function(Q, Qequipment, Qmodule, Prop_preserve) {
  Qpreserve <- Prop_preserve * Qmodule
  #on transforme tous les objects en matrice de mme dimensions
  Qpreserve_mat <-
    matrix(
      data = rep(Qpreserve, ncol(Q)),
      nrow = length(Qpreserve),
      ncol = ncol(Q),
      byrow = FALSE
    )
  Qequipement_mat <-
    matrix(
      data = rep(Qequipment, ncol(Q)),
      nrow = length(Qequipment),
      ncol = ncol(Q),
      byrow = FALSE
    )
  flow_without_Qpreserve <- as.matrix(pmax(Q - Qpreserve_mat, 0))
  Qturb <-
    pmin(flow_without_Qpreserve, Qequipement_mat) #matrix of turbine flow
  # Turbine flow is nil when flow is lower than preserved flow  (10 % du module interannuel Qi).
  # beyond that it increases progressively until it gets to equipment flow (min between actual flow and equipment flow)
  return(Qturb / Q) #ratio of turbine flow
}

#  PRETTY_TABLE METHOD ---------------------

#' pretty_table method for BaseEdaRiosRiversegmentsDamTurb
#' 
#' Create different set of tables to summarize the hydropower dam dataset
#' @param object An object of class BaseEdaRiosRiversegmentsDamTurb
#' @param species eel or sat
#' @retun A list of tables with "nb" = nb of turbines per emu, "typ" = the type of turbine used,
#'  "hyp" = the hypotheses used for calculations in Kaplan and Francis, "hypQ" = hypotheses
#'  used for the flow of turbine, this might affect the calculation of the mortality
#'  at dam level as the proportion of flow going into different turbines might change. 
#' @author Cedric Briand \email{cedric.briand@@eaux-et-vilaine.bzh}} Marion legrand.
setMethod(
  "pretty_table",
  signature = signature("BaseEdaRiosRiversegmentsDamTurb"),
  definition = function(object,
                        species = c("eel", "sat")
  ){
    species <- match.arg(species)
    typecalc <- ifelse(species == "eel", "typecalca", "typecalcs")
    ref_formula <- ifelse(species == "eel", "ref_formula_ang", "ref_formula_sat")
    
    # data on calculation are stored in a list separated by & and _ for sub_types
    # theses lines take them in a table
    # object <- turb_rios

    suppressWarnings(tmt <- left_join(
      object@tablemortalityturbine |>
        select(idsegment, 
               typecalc = all_of(typecalc),
               typ_turbine_calcul, 
               ref_formula = all_of(ref_formula)) |>
          separate_wider_delim(cols = typecalc, 
                               delim = "&", 
                               names = c("calc", "hyp", "formula"),
                               too_few = "align_start") |>
          separate_wider_delim(cols = "hyp", 
                               delim = "+",
                               names = c("hyp1", "hyp2", "hyp3", "hyp4"),
                               too_few = "align_start"),
      object@data |> select(emu, idsegment),
      by = "idsegment"
    ))
    
    # Vectors to qualify data
    # 1= (full) all data are available for calculations
    # 2= (supplementary assumption)
    # 2_1 equiment_flow, assumption the turbines have equal flow and turbine flow missing is replaced by hpp max turbine flow
    # 2_2 blades if the number of blades is not there add missing blades
    # 2_3 missing equipment flow (for the moment this is no longer used)
    # 2_4 Calculation of turbine diameter (From Rotation speed and Q)
    # 2_5 Calculation of turbine diameter (From Q)
    # 2_6 Dam_height (not present in HPP table => collected at dam level)
    # 2_7 Rotation speed Francis
    # 2_8 Diameter Francis
    # 3= Formula used
    # 3_1 applied formula calculation according to .formulek (kaplan) (default is "Larinier_Travade_2002") check  hpp_turb[, "ref_formula_sat"]
    # 3_2 applied formula calculation according to .formulef (francis (default is"Tomanova_2023_QHL")  check  hpp_turb[, "ref_formula_sat"]
    # 3_3 Default for Pelton or VLH 
    # 3_4 =  QND  Eel mortalities Gomes and larinier 2008
    # 3_5 =  QN  Eel mortalities Gomes and larinier 2008
    # 3_7 =  ND  Eel mortalities Gomes and larinier 2008
    # 3_8 =  Taux de mortalite pour les Pelton ou Ichtyocompatibles
    # 4= (Mean.) Average all types : we don't know the type of turbines
    # Average values kaplan 4_1
    # Average values francis 4_2
    # Average values All 4_3
    # 5 Fine grid
    
    # Calculation ---------------
    # les Typa1 et Typa5 are full type Typa2-3-4 correspond always to sub-type
    # first separation according to full calculation, calculation with hyp, 
    # extrapolation (Mean)
    if (any(!tmt$calc %in% c("2","3","4","5"))) {
    stop("Unexpected value in calc, it this error happens it means that in the
    first part of column typcalca (eel) or typcalcs (salmon) you have another
         value than 2,3,4 or 5, the calculation is stopped as this probably
         indicates a bug when building data using update_code in turbine_mortality
         method")
    }
    tmt$calc <- replace_values(tmt$calc,
                               from = c("2", "3", "4", "5"),
                               to = c("Hyp", "Full", "Mean", "Grid"))
    
    # hypotheses ------------
    # 
    # typa1 (first column)
    fn_test <- function(data, lab = "2_1"){
      test <- data$hyp1 == lab | 
        data$hyp2 == lab | 
        data$hyp3 == lab | 
        data$hyp4 == lab
      test[is.na(test)] <- FALSE
      return(test)
    }
    tmt$H_Q_turb <- FALSE
    tmt$H_Q_turb[fn_test(tmt,"2_1")] <- TRUE
    tmt$H_Nb_pal <- FALSE
    tmt$H_Nb_pal[fn_test(tmt,"2_2")] <- TRUE
    # 2_3 currently does not exist 
    tmt$H_Diam <- FALSE
    tmt$H_Diam[fn_test(tmt,"2_4")] <- TRUE
    tmt$H_Diam[fn_test(tmt,"2_5")] <- TRUE
    tmt$H_Diam[fn_test(tmt,"2_8")] <- TRUE
    tmt$H_H <- FALSE
    tmt$H_H[fn_test(tmt,"2_6")] <- TRUE 
    tmt$H_Vit_rot <- FALSE
    tmt$H_Vit_rot[fn_test(tmt,"2_7")] <- TRUE
    
    # formula -----------------
    # 3_1 applied formula calculation according to .formulek (kaplan) (default is "Larinier_Travade_2002") check  hpp_turb[, "ref_formula_sat"]
    # 3_2 applied formula calculation according to .formulef (francis (default is"Tomanova_2023_QHL")  check  hpp_turb[, "ref_formula_sat"]
    # 3_3 Default for Pelton or VLH 
    # note we don't use it, instead we use the content of ref_formula
    tmt$formula <- NA
    tmt$formula[tmt$formula == "4_1"] <- "M_Kaplan"
    tmt$formula[tmt$formula == "4_2"] <- "M_Francis"
    tmt$formula[tmt$formula == "4_3"] <- "M_All" 
    tmt$formula[tmt$formula == "3_1"] <- "Default Kaplan eel" 
    tmt$formula[tmt$formula == "3_2"] <- "Default Francis eel" 
    tmt$formula[tmt$formula == "3_3"] <- "Default Pelton or VLH eel" 
    tmt$formula[tmt$formula == "3_4"] <- "Kaplan(QND) salmon"
    tmt$formula[tmt$formula == "3_7"] <- "Francis F salmon"
    tmt$formula[tmt$formula == "3_8"] <- "Default Pelton or VLH salmon"
    
    # "nb" table -------------------------------------------------------------
    
    nb <- tmt |>
      summarise(N = n(), .by = c("emu", "typ_turbine_calcul")) |>
      rename("Turbine_type" = "typ_turbine_calcul", "Area" = "emu") |>
      arrange(Area, Turbine_type)
    
    # "typ" table ----------------------------------------------------------------
    
    
    typ <- tmt |>
      summarise(n = n(), .by = c("emu", "typ_turbine_calcul", "ref_formula")) |>
      rename("Formula" = "ref_formula", "Area" = "emu") |>
      pivot_wider(
        names_from = "typ_turbine_calcul",
        values_from = n,
        values_fill = 0
      ) |>
      arrange(Area, Formula)
    

    # "hyp" table for formula kaplan and francis ---------------------------------------
    
    hyp <- tmt |>
      select(
        emu, typ_turbine_calcul, calc, ref_formula, H_Q_turb, H_Nb_pal, H_Diam, H_H,
        H_Vit_rot
      ) |>
      filter(
        typ_turbine_calcul %in% c("Kaplan", "Francis"),
        calc == "Hyp",
        !grepl("Mean", ref_formula)
      ) |>
      pivot_longer(
        cols = starts_with("H_"),
        names_to = "hyp"
      ) |>
      summarize(
        n = sum(value, na.rm = TRUE),
        .by = c("emu", "typ_turbine_calcul", "ref_formula", "hyp")
      ) |>
      pivot_wider(
        names_from = hyp,
        values_from = n,
        values_fill = 0
      ) |>
      rename(
        "Formula" = "ref_formula",
        "Area" = "emu",
        "Turbine_type" = "typ_turbine_calcul"
      ) |>
      arrange(Area, Turbine_type)

    
    
    # "hypQ" table for flow -----------------------------
    # note : applies to all turbines types 
    
    hypQ <- tmt |>
      select(emu, typ_turbine_calcul, calc, ref_formula, H_Q_turb) |>
      filter(
        calc == "Hyp",
        !grepl("Mean", ref_formula),
        !is.na(H_Q_turb)
      ) |>
      summarize(
        n = n(),
        .by = c("emu", "typ_turbine_calcul", "ref_formula")
      ) |>
      rename(
        "Formula" = "ref_formula",
        "Area" = "emu",
        "Turbine_type" = "typ_turbine_calcul"
      ) |>
      arrange(Area, Turbine_type)
    
    return(list(nb = nb, 
                typ = typ,
                hyp = hyp,
                hypQ = hypQ))
  })


