#' @title BaseEdaRiosRiversegmentsDam class
#' @note daughter class of BaseEdaRiosriversegments
#' the joinschema should be processed ahead the class to contain all usefull informations
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @slot data="data.frame" inherited from BaseEda
#' @slot baseODBC "character" inherited from BaseEda
#' @slot table the name of the table to load inherited from BaseEda
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot schema "character" the schema name of the table inherited from BaseEda
#' @slot jointable "character" the table to join with the Rios inherited from BaseEdaRios
#' @slot joinschema "character" the schema to join with the Rios inherited from BaseEdaRios
#' @slot traveled_segments the vector of all segments traveled when getting upstream in the rivers inherited from BaseEdaRios
#' @slot zonegeo "character" the area of the Rios selected for the analysis (France Spain Portugal or All)
#' @slot emu  A vector of emu.
#' @slot basin A vector of bassin.
#' @slot datadam "data.frame" the data from the dam
#' @slot dam_rn_dwn  table joining each dam with the dam downstream
#' @slot shp  shape of rivers
#' @slot shpdam  shape of dams
#' @example object=new("BaseEdaRiosRiversegmentsDam")
setClass(
    Class = "BaseEdaRiosRiversegmentsDam",
    representation = representation(
        join_obstruction_rn_downstream = "character",
        joinschema = "character",
        jointable = "character",
        # this is view_obstruction
        datadam = "data.frame",
        dam_rn_dwn = "data.frame",
        dbeel_view_pass = "data.frame",
        dbeel_view_score = "data.frame",
        shpdam = "ANY"
    ),
    prototype = prototype(),
    contains = "BaseEdaRiosRiversegments"
)

setMethod(
    "initialize", "BaseEdaRiosRiversegmentsDam",
    function(.Object,
             datadam = data.frame(),
             jointable = "view_obstruction",
             joinschema = "sudoang",
             join_obstruction_rn_downstream = "france.join_obstruction_rn_downstream",
             ...) {
        .Object <-
            callNextMethod(.Object, ...) # ... passes other arguments to BaseEdaRios Initialize method
        .Object@join_obstruction_rn_downstream <-
            join_obstruction_rn_downstream
        .Object@jointable <- jointable
        .Object@joinschema <- joinschema

        # 			.Object@zonegeo <- Object@zonegeo
        # 			.Object@emu <- Object@emu
        # 			.Object@basin <- Object@basin
        # 			.Object@joinschema <- Object@joinschema
        # 			.Object@jointable <- Object@jointable
        # 			.Object@traveled_segments <- Object@traveled_segments
        # 			.Object@shp <- Object@shp
        #
        # if (length(.Object@zonegeo)>1) stop("multiple countries are not developped for BaseEdaRiosRiversegmentsDam, only BaseEdaRios")
        return(.Object)
    }
)


# setValidity("BaseEdaRiosRiversegmentsDam",function(object)
# 	{
# 	  rep1=object@joinschema=="geobs2010"|object@joinschema=="oria"|object@joinschema=="ireland"|object@joinschema=="dbeel"
# 	  tx1="the joinschema should only be geobs2010 or oria or ireland or dbeel"
# 	  rep2=object@jointable=="Dam_Rios_500_final"|object@jointable=="obstacles_Rios_500"|object@jointable=="Dam_Rios_500_final_gid"|object@jointable=="salmonbarriers_Rios_300"
# 	  tx2="the jointable should only be Dam_Rios_500 or obstacles_Rios_500 or Dam_Rios_500_final_gid or salmonbarriers_Rios_300"
# 	  return(ifelse(rep1 & rep2 , TRUE ,c(tx1,tx2)[!c(rep1,rep2)]))
# 	})

#' Method to transform from BaseEdaRiosRiversegmentsDam class to BaseEdaRios class
setAs("BaseEdaRiosRiversegmentsDam", "BaseEdaRios", function(from) {
    bb <- new(
        "BaseEdaRios",
        table = from@table,
        prkey = from@prkey,
        schema = from@schema,
        zonegeo = from@zonegeo,
        emu = from@emu,
        basin = from@basin,
        shp = from@shp
    )
    return(bb)
})


#' deprecated
#' load method for BaseEdaRiosRiversegmentsDam , this method will load the usefull layer from the database into data slot
#' but only for the geographical area selected (france) as the Rios is too big. A class BaseEdaDams exists to extract only dams.
#' this method works with a chaining of rivers and is intended to be used with cumulated_dam_impact()
#' @note the function has been adpated to try to diminish the time, by selecting within EMU and also by querying only
#' daughter tables as the index are running there (eg in spain.rn not dbeel_river.rn)
#' @returnType Object of class BaseEdaRiosRiversegmentsDam
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @example
#' object=new("BaseEdaRiosRiversegmentsDam", baseODBC="baseODBCrios",schema="dbeel",table="rn",joinschema="sudoang",jointable="dbeel_obstruction_place")
#'
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod(
    "loaddb",
    signature = signature("BaseEdaRiosRiversegmentsDam"),
    definition = function(object,
                          base = c(
                              getOption("eda.dbname"),
                              getOption("eda.host"),
                              getOption("eda.port"),
                              getOption("eda.user"),
                              getOption("eda.password")
                          )) {
        cat(
            paste(
                "Calling loadb method for",
                object@zonegeo,
                object@basin,
                object@emu,
                "be sure to have updated the jointable object \n"
            )
        )

        if (length(object@zonegeo) > 1) {
            stop("method not developped for length(object@zonegeo) >1")
        }
        ###########################
        # initialize for glue_sql
        ###########################
        con <- DBI::dbConnect(
            drv = RPostgres::Postgres(),
            host = getOption("eda.host"),
            dbname = getOption("eda.dbname"),
            user = getOption("eda.user"),
            port = getOption("eda.port"),
            password = getOption("eda.password")
        )
        on.exit(dbDisconnect(con))
        ################################
        # loading the data for the Dam (only riversegments with dams are loaded)
        ################################
        requete <- new("RequeteODBCwhere")
        requete@baseODBC <- get(object@baseODBC, .GlobalEnv)

        # dealing choice of country (I will not use the choice 'all' there)
        if (object@zonegeo %in% c("Spain", "France", "Portugal")) {
            countrycode <-
                switch(object@zonegeo,
                    France = "FR",
                    Spain = "SP",
                    Portugal = "PT"
                )
            countryschema <- tolower(object@zonegeo)
            joinschema <-
                object@joinschema # this is redundant with contryschema perhaps simplify later...
            jointable <- object@jointable
            # whered is the where clause from dams, we try to restrict to country code....
            whered <-
                glue::glue_sql(" WHERE country= {countrycode}", .con = con)
            # fromr is the river (rn) table
            # we pick rivers from daughther tables (not the dbeel one where indexes don't run)
            # eg france.rn not dbeel.rn
            fromr <-
                glue::glue_sql(
                    " FROM {`countryschema`}.rn JOIN {`countryschema`}.rna ON rn.idsegment=rna.idsegment",
                    .con = con
                )
            # after some testing using direct st_dwithin projection,
            # it seems really that creating a joining table is the road forward
            # it only takes a few second
            # so  here we project the two table (dam and segment) in  a joining table
            # (named rd in the script) and then use on
            fromdr <-
                glue::glue_sql(" FROM {`joinschema`}.{`jointable`}", .con = con)
            # currently we have only done tests from within a country....
        } else {

        }

        # since the where clause is always specified above,
        # dealing with choice of emu, can only be a and clause
        if (length(object@emu) > 0) {
            # in that case there is no where clause
            emu <- object@emu
            andemu <-
                glue::glue_sql(" AND emu in ({emu*})", .con = con)
        } else {
            andemu <- ""
        }
        # choice for basin names.... this is because some of the emu in spain
        # are regions not basin and hence some downstream segments are never called....
        if (length(object@basin) > 0) {
            # in that case there is no where clause
            basin <- object@basin
            andbasin <-
                glue::glue_sql(" AND basin in ({basin*})", .con = con)
        } else {
            andbasin <- ""
        }


        requete@select <-
            glue::glue_sql(
                "with d as (
                  SELECT
                  * FROM sudoang.dbeel_obstruction_place o JOIN
                  sudoang.dbeel_physical_obstruction p on  o.op_id=p.ob_op_id",
                whered,
                "),
                  /*
                  * dams ... I collect rna to get emu variable...
                  */
                  r AS (SELECT rn.idsegment,
                  rn.country,
                  rna.basin,
                  rna.emu,
                  geom",
                fromr,
                andemu,
                andbasin,
                "),
                  dr as (SELECT * ",
                fromdr,
                "),
                  /*
                  joined dams
                  */
                  jd as (
                  SELECT
                  d.op_id,
                  /*
                  op_gis_systemname,
                  op_gis_layername,
                  op_gislocation,
                  op_placename,
                  op_no_observationplacetype, */
                  d.country AS dam_country,
                  /*
                  op_op_id,
                  id_original,
                  ob_id,
                  ob_no_origin,
                  ob_no_type,
                  ob_no_period,
                  ob_starting_date,
                  ob_ending_date,
                  ob_op_id,
                  ob_dp_id,
                  ot_no_obstruction_type,
                  ot_obstruction_number,
                  ot_no_mortality_type,
                  ot_no_mortality,
                  po_no_obstruction_passability, */
                  case when po_obstruction_height>200 then 200
                  else po_obstruction_height end ,
                  po_downs_pb, /*
                  po_downs_water_depth,
                  po_presence_eel_pass,
                  po_method_perm_ev,
                  po_date_presence_eel_pass,
                  po_turbine_number,
                  fishway_type, */
                  r.idsegment,
                  r.country,
                  r.basin,
                  r.emu,
                  st_distance(r.geom,d.the_geom) as distance
                  from d
                  JOIN dr ON d.op_id=dr.op_id
                  JOIN r ON r.idsegment=dr.idsegment
                  order by idsegment, distance desc),
                  /*
                  joined dams unique
                  */
                  jdu AS (
                  select distinct on (op_id) * from jd ),
                  /*
                  sum dams
                  */
                  sumd AS (
                  select
                  distinct on (idsegment) idsegment,
                  coalesce(sum(nbdams),0) as nbdams,
                  coalesce(sum(height),0) as c_height,
                  country,
                  emu
                  /*
                  sum(heightp) as c_heightp,
                  sum(heightp08) as c_heightp08,
                  sum(heightp12) as c_heightp12,
                  sum(heightp15) as c_heightp15,
                  sum(heightp2) as c_heightp2,
                  sum(score) as c_score
                  */
                  from (
                  select jdu.idsegment,
                  1 as nbdams,
                  coalesce(po_obstruction_height,0) as height,
                  jdu.country,
                  jdu.emu,
                  jdu.basin
                  /*
                  coalesce(heightp,0)as heightp,
                  case when coalesce(heightp,0)>1 then coalesce(heightp,0) else power(coalesce(heightp,0),0.8) end as heightp08,
                  case when coalesce(heightp,0)<1 then coalesce(heightp,0) else power(coalesce(heightp,0),1.2) end as heightp12,
                  case when coalesce(heightp,0)<1 then coalesce(heightp,0) else power(coalesce(heightp,0),1.5) end as heightp15,
                  case when coalesce(heightp,0)<1 then coalesce(heightp,0) else power(coalesce(heightp,0),2) end as heightp2,
                  coalesce(obs_impact,0) as score
                  */
                  from jdu) sub
                  group by idsegment,country, emu, basin)
                  SELECT * FROM sumd"
            )
        # clean up the query
        # glue sql keeps the query nicely, copy it from the console using requete@select to test it
        # requete@order_by=paste(" ORDER BY ",object@prkey,sep="")
        t1 <- Sys.time()
        requete <- connect(requete, base)
        object@datadam <- requete@query
        cat(paste("dam data loaded:", nrow(object@datadam), "lines \n"))
        cat(paste("time for query on dams (mins) =", round(
            difftime(Sys.time(), t1, units = "mins"), 2
        ), " \n"))
        ###################################
        # loading the data from the riversegments (all riversegments are loaded)
        ######################################
        rios <-
            as(object, "BaseEdaRios") # extract rios from current class to use loaddb method there
        t2 <- Sys.time()
        rios <- loaddb(rios)
        object@data <- rios@data
        cat(paste(
            "data from the riversegments loaded:",
            nrow(object@data),
            "lines \n"
        ))
        cat(paste("time for query on rivers (mins) =", round(
            difftime(Sys.time(), t2, units = "mins"), 2
        ), " \n"))
        idsegments <- object@data[, 2]
        idsegments_dam <- object@datadam[, 1]
        othersegment <- idsegments[!idsegments %in% idsegments_dam]
        # str(object@datadam)
        segments_without_dams <- data.frame(
            "idsegment" = othersegment,
            "nbdams" = 0,
            "c_height" = 0,
            "country" = countrycode,
            "emu" = object@data$emu[!idsegments %in% idsegments_dam]
        )
        object@datadam <- rbind(object@datadam, segments_without_dams)
        if (nrow(object@datadam) != nrow(object@data)) {
            warnings(
                "nrow(objectdatadam) != nrow(object@data) this is unexpected and shouldn't happen, there is something wrong please check "
            )
        }
        on.exit(dbDisconnect(con))
        return(object)
    }
)

# TODO 2023 program with EMU or bassin
#' load method for BaseEdaRiosRiversegmentsDam , this method has
#' been developped to use the table joining all segments with dams downstream
#' @returnType Object of class BaseEdaRiosRiversegmentsDam
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @example
#' object=new("BaseEdaRiosRiversegmentsDam", baseODBC="baseODBCrios",schema="dbeel",table="rn",joinschema="montepomi",jointable="dbeel_obstruction_place")
#' object <- dam_rios_p
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod(
    "loaddb2",
    signature = signature("BaseEdaRiosRiversegmentsDam"),
    definition = function(object, base = c(
                              getOption("eda.dbname"),
                              getOption("eda.host"),
                              getOption("eda.port"),
                              getOption("eda.user"),
                              getOption("eda.password")
                          )) {
        cat(paste0(
            "Calling loadb2 method for",
            " zonegeo :", paste(object@zonegeo, collapse = ","),
            ", emu:", paste(object@emu, collapse = ","),
            ", basin:", paste(object@basin, collapse = ","),
            ", class  BaseEdaRiosRiversegmentsDam",
            "\n"
        ))
        cat(
            "Attention use loaddb() with cumulated_dam_impact (the version using routing from downstream) and loaddb2() with cumulated_dam_impact2  (the version using the join_obstruction_rn_downstream big big table)\n"
        )
        ###########################
        # initialize for glue_sql
        ###########################
        con <- DBI::dbConnect(
            drv = RPostgres::Postgres(),
            host = getOption("eda.host"),
            dbname = getOption("eda.dbname"),
            user = getOption("eda.user"),
            port = getOption("eda.port"),
            password = getOption("eda.password")
        )
        on.exit(dbDisconnect(con))
        ################################
        # loading downstream riversegments
        ################################


        mainquery <- glue::glue_sql("SELECT join_obstruction_rn_downstream.* FROM ", object@join_obstruction_rn_downstream,
            " JOIN ", object@schema, ".", " rn_rna ON join_obstruction_rn_downstream.idsegmentsource = rn_rna.idsegment",
            .con = con
        )
        if (any(object@zonegeo != "all")) {
            level_key <- c(
                "France" = "FR",
                "Spain" = "SP",
                "Portugal" = "PT"
            )
            zone <- dplyr::recode(object@zonegeo, !!!level_key)
            where <- glue::glue_sql(" WHERE country in ({zone*})", .con = con)
        } else if (object@zonegeo == "all") {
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
        t1 <- Sys.time()
        requete <- paste0(mainquery, where, andemu, andbasin, ";")
        object@dam_rn_dwn <- dbGetQuery(con, requete)

        cat(paste(
            object@join_obstruction_rn_downstream,
            "  loaded",
            nrow(object@dam_rn_dwn),
            "lines\n"
        ))
        cat(paste(
            "time for query on downstream path (mins) =",
            round(difftime(Sys.time(), t1, units = "mins"), 2),
            " \n"
        ))

        ################################
        # loading the datadam table
        ################################

        t1 <- Sys.time()
        # In the following the two join only serve to restrict on basin and emu by joining the rn_rna table
        mainquery <-
            glue::glue_sql("SELECT ", "o.* FROM ", object@joinschema, ".", object@jointable, " o",
                " JOIN ", object@joinschema, ".", "join_obstruction_rn jo ON jo.op_id = o.op_id",
                " JOIN ", object@schema, ".", " rn_rna ON jo.idsegment = rn_rna.idsegment",
                .con = con
            )

        if (any(object@zonegeo != "all")) {
            level_key <- c(
                "France" = "FR",
                "Spain" = "SP",
                "Portugal" = "PT"
            )
            zone <- dplyr::recode(object@zonegeo, !!!level_key)
            where <- glue::glue_sql(" WHERE rn_rna.country in ({zone*})", .con = con)
        } else if (object@zonegeo == "all") {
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

        requete <- paste0(mainquery, where, andemu, andbasin, ";")


        object@datadam <- dbGetQuery(con, requete)
        cat(paste(
            "dam data loaded (@datadam):",
            nrow(object@datadam),
            "lines \n"
        ))
        cat(paste("time for query on dams (mins) =", round(
            difftime(Sys.time(), t1, units = "mins"), 2
        ), " \n"))

        ###################################
        # loading the data from the riversegments (all riversegments are loaded)
        ######################################

        rios <-
            as(object, "BaseEdaRios") # extract rios from current class to use loaddb method there
        t2 <- Sys.time()
        rios <- loaddb(rios)
        object@data <- rios@data
        rm(rios)
        cat(paste(
            "data from the riversegments loaded:",
            nrow(object@data),
            "lines \n"
        ))
        cat(paste("time for query on rivers (mins) =", round(
            difftime(Sys.time(), t2, units = "mins"), 2
        ), " \n"))
        idsegments <- object@data[, 2]
        object@dam_rn_dwn <-
            object@dam_rn_dwn[object@dam_rn_dwn$idsegmentsource %in% idsegments, ]
        cat(paste(
            "Final join_downstream_obstruction_rn size",
            nrow(object@dam_rn_dwn),
            "\n"
        ))
        idsegments_dam <- object@datadam[, 1]
        othersegment <- idsegments[!idsegments %in% idsegments_dam]
        # str(object@datadam)
        if (nrow(object@datadam) != nrow(object@data)) {
            warnings(
                "nrow(objectdatadam) != nrow(object@data) this is unexpected and shouldn't happen, there is something wrong please check "
            )
        }


        ######################################
        # loading the data from dbeel_view_pass
        ######################################
        t3 <- Sys.time()
        requete <-
            glue::glue_sql("SELECT dbeel_view_pass.* FROM ", object@joinschema, ".dbeel_view_pass;", .con = con)

        object@dbeel_view_pass <- dbGetQuery(con, requete)
        # Restricting the number of data to the loaded dam
        object@dbeel_view_pass <- object@dbeel_view_pass[object@dbeel_view_pass$ob_id %in% object@datadam$ob_id, ]


        cat(paste("time for query on pass (mins) =", round(
            difftime(Sys.time(), t3, units = "mins"), 2
        ), " \n"))
        cat(sprintf("number of rows for dbeel_view_pass :%s \n", nrow(object@dbeel_view_pass)))

        ######################################
        # loading the data from view_score
        ######################################
        t4 <- Sys.time()
        requete <-
            glue::glue_sql("SELECT dbeel_view_score.* FROM ", object@joinschema, ".dbeel_view_score;", .con = con)

        object@dbeel_view_score <- dbGetQuery(con, requete)
        # Restricting the number of data to the loaded dam
        object@dbeel_view_score <- object@dbeel_view_score[object@dbeel_view_score$ob_id %in% object@datadam$ob_id, ]

        cat(paste("time for query on score (mins) =", round(
            difftime(Sys.time(), t4, units = "mins"), 2
        ), " \n"))
        cat(sprintf("number of rows for dbeel_view_score :%s \n", nrow(object@dbeel_view_score)))

        on.exit(dbDisconnect(con))
        return(object)
    }
)

# schema="montepomi"
# object="dam_rios_p"

setMethod(
    "loadshp",
    signature = signature("BaseEdaRiosRiversegmentsDam"),
    definition = function(object, geom = "the_geom", schema = "sudoang", table = "dbeel_obstruction_place") {
        # open connexion for glue_sql
        cat("loading river data using BaseEdaRios loadshp method (slot shp) \n")
        rios <- as(object, "BaseEdaRios")
        rios <- loadshp(rios)
        object@shp <- rios@shp
        cat("loading dam data in slot shpdam \n")

        con <- DBI::dbConnect(
            drv = RPostgres::Postgres(),
            host = getOption("eda.host"),
            dbname = getOption("eda.dbname"),
            user = getOption("eda.user"),
            password = getOption("eda.password")
        )
        on.exit(dbDisconnect(con))
        #    # get distant server name
        #    dsn <-  paste0(
        #      "PG:dbname='",
        #      getOption("eda.dbname"),
        #      "' host='",
        #      getOption("eda.host"),
        #      "' port='",
        #      getOption("eda.port"),
        #      "' user='",
        #      getOption("eda.user"),
        #      "' password='",
        #      getOption("eda.password"),
        #      "'"
        #    )
        # name of the layer according to zonegeo
        schema <- object@joinschema
        table <- object@jointable
        basin <- object@basin
        emu <- object@emu
        layer <- paste0(schema, ".", table)
        zone <-
            switch(object@zonegeo,
                France = "FR",
                Spain = "SP",
                Portugal = "PT"
            )
        key <- "op_id"
        if (zone != "all") {
            where <- glue::glue_sql(.con = con, "WHERE country= {zone}")
        } else {
            where <- TRUE
        }

        # query the where clause serves nothing but this way I have two and clauses

        query <-
            glue::glue_sql("select r.{`key`}, the_geom as geom from {`schema`}.{`table`} r ",
                where,
                .con = con
            )
        object@shpdam <- st_read(dsn = con, query = query)
        object@shpdam <- object@shpdam %>%
            inner_join(
                object@dam_rn_dwn %>% filter(vecteurchemin == idsegmentsource) %>% select(idsegmentsource, op_id) %>% rename(idsegment = idsegmentsource)
            ) %>%
            inner_join(object@data) %>%
            select(idsegment, op_id, geom)
        return(object)
    }
)

#' Method to calculate variables related to dams with the Dam database
#' this method should write into the database the following columns
#' @param plot should there be a plot
#' @param nstep number of expected steps (for colorramp calculation, otherwise brown)
#' @param frontier : in this case, frontier segments are added to dowstream segments and their calculation are kept
#' @param Map print the final map, default like plot
#' @param columns Name of the column that need to be udpated at the frontier
#' @param columnsbase Name of the column name in database for the data that need to be udpdated at the frontier
#' nbdams : the number of dam of the riversegment
#' cs_nbdams : the number of dams cumulated from the sea included those within the riversegment
#' c_height  : the cumulated heigth of dams within the riversegment
#' cs_height  : the cumulated heigth of dams from the sea including those within the riversegment
#' c_score : the cumulated score of dams within the riversegment
#' cs_score the cumulated score of dams from the sea including those within the riversegment
#' @returnType Object of class BaseEdaRios#'
#' @return BaseEdaRios
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#'  pour la debug object<-dam_rios
#' Vilaine 234706
setMethod(
    "cumulated_dam_impact",
    signature = signature("BaseEdaRiosRiversegmentsDam"),
    definition = function(object,
                          plot = FALSE,
                          nstep = 100,
                          sleep = NULL,
                          frontier = FALSE,
                          finalmap = NULL,
                          columns,
                          columnsbase) {
        ###########################
        # initialize
        ###########################
        if (nrow(object@datadam) != nrow(object@data)) {
            warnings(
                "nrow(objectdatadam) != nrow(object@data) this is unexpected and shouldn't happen, you should use loaddb not loadb2 "
            )
        }

        # index is a function that returns the line number of a given riversegment
        if (is.null(finalmap)) {
            finalmap <-
                plot
        } else if (!is.logical(finalmap)) {
            stop("Map must be logical")
        }

        index <- function(vec) {
            return(match(vec, river$idsegment))
        }
        river <- object@data[order(object@data$idsegment), ]
        dam <- object@datadam[order(object@datadam$idsegment), ]

        # the two datasets must have exactly the same riversegment data
        stopifnot(all(river$idsegment == dam$idsegment))
        stopifnot(nrow(river) == nrow(dam))
        # index_sea_node<-river$riversegment==234706


        if (!frontier) {
            # we start with the cs_height value of downstream segment

            index_sea_node <- river$issea == 1 & !is.na(river$issea)

            sea_node <- river[index_sea_node, ]
            # dam impact are added to the donwstream part of the segments
            dam[index_sea_node, "cs_height"] <-
                dam[index_sea_node, "c_height"]
            dam[index_sea_node, "cs_nbdams"] <-
                dam[index_sea_node, "nbdams"]
        } else {
            updatefrontier <- function() {
                pool <- pool::dbPool(
                    drv = dbDriver("PostgreSQL"),
                    dbname = options("sqldf.RPostgreSQL.dbname")[[1]],
                    host = options("sqldf.RPostgreSQL.host")[[1]],
                    user = options("sqldf.RPostgreSQL.user")[[1]],
                    password = passwordlocal
                )

                # initial checks
                con <- poolCheckout(pool)
                on.exit(dbDisconnect(con))

                # get data from across the frontier
                # collect data using nextdownidsegment, from the name of the foreign key, we extract the table
                # we use those with a majority, a warning will be issued if several countries are found
                key <- object@prkey
                datadam <-
                    merge(dam[, c("idsegment", "nbdams", "c_height", "country")], object@data,
                        by =
                            "idsegment"
                    )
                datadamfrontier <-
                    datadam[datadam$isfrontier == 1 &
                        !is.na(datadam[datadam$isfrontier]), ]
                frontier_downstream_segments <-
                    datadamfrontier[, "nextdownidsegment"]
                frontier_downstream_segments <-
                    frontier_downstream_segments[!is.na(frontier_downstream_segments)]
                country <- substring(frontier_downstream_segments, 1, 2)
                if (length(unique(country)) > 1) {
                    warning(paste(
                        "Attention, you have more than one country in idsegments :",
                        paste(unique(country), collapse = ",")
                    ))
                }
                country <- names(table(country)[which.max(table(country))])
                foreign_country_schema <-
                    switch(country,
                        FR = "france",
                        SP = "spain",
                        PT = "portugal"
                    )
                query <-
                    glue::glue_sql(
                        "SELECT idsegment,{`columnsbase`*} FROM {`foreign_country_schema`}.rna
                      WHERE ",
                        key,
                        " in ({frontier_downstream_segments*})",
                        .con = con
                    )
                error <- vector()
                tryCatch(
                    {
                        dataforeign <- dbGetQuery(con, sqlInterpolate(ANSI(), query))
                    },
                    error = function(e) {
                        cat(e)
                    }
                )
                poolReturn(con)
                cat(paste(
                    "collecting data from across the frontier",
                    nrow(dataforeign),
                    "rows\n"
                ))
                dataforeign <-
                    dplyr::rename(dataforeign, nextdownidsegment = idsegment)
                dataforeign <-
                    merge(dataforeign, datadam[, c("idsegment", "nextdownidsegment")])
                return(dataforeign)
            }

            # updating the data using the foreign country data
            dataforeign <-
                updatefrontier() # called as it has been chosen to "replace the table"
            river[index(dataforeign$idsegment), columnsbase] <-
                dataforeign[, columnsbase]


            index_downstream <-
                (river$issea == 1 & !is.na(river$issea)) |
                    (river$isfrontier == 1 & !is.na(river$isfrontier))
            sea_node <- river[index_downstream, ]
            # no change in cs_height ...
            cumheightdam <- river[index_downstream, "cumheightdam"]
            cumheightdam[is.na(cumheightdam)] <- 0
            cumnbdam <- river[index_downstream, "cumnbdam"]
            cumnbdam[is.na(cumnbdam)] <- 0
            dam[index_downstream, "cs_height"] <-
                cumheightdam + dam[index_downstream, "c_height"]
            dam[index_downstream, "cs_nbdams"] <-
                cumnbdam + dam[index_downstream, "nbdams"]
        }


        # dam[index_sea_node, "cs_score"] <- dam[index_sea_node," c_score"]
        # Creation d'un barre de progression
        progres <- winProgressBar(
            title = "progression noeuds",
            label = paste("progression",
                min = 0,
                max = 1
            ),
            initial = 0,
            width = 400
        )

        # le nexdownid pointe vers wso1, je cre une colonne qui donne le riversegment de la couche au lieu du wso1
        # river[,"nextdownid_gid"]<-river[match(river[,"nextdownid"],river[,"wso1_id"]),"riversegment"]
        traveled_segments <- sea_node[, "idsegment"]
        # viewvector(Damriver,vecteurid=traveled_segments,viewname="v1")
        cur_seg <- sea_node[, "idsegment"]
        etape <- 0

        plotsub <- function(seg, col) {
            shp <- object@shp
            shp <- shp[shp$idsegment %in% seg, ]
            plot(shp, col = col, add = TRUE)
        }

        if (plot) {
            layout(1)
            plot(st_geometry(object@shp), col = "grey")
            # m<-outer(1:20,1:20,function(x,y) sin(sqrt(x*y)/3))
            colvec <-
                colorRampPalette(RColorBrewer::brewer.pal(8, "RdYlGn"))(nstep)
            #   filled.contour(m,color.palette=col)
        }

        while (length(cur_seg) != 0) {
            if (!is.null(sleep)) {
                Sys.sleep(sleep)
            }
            etape <- etape + 1
            if (plot) {
                if (etape > nstep) {
                    col <- "brown"
                } else {
                    col <- colvec[etape]
                }

                plotsub(cur_seg, col = col)
            }
            # print(cur_seg) ;print("\n")
            # set la barre de progression secondaire
            setWinProgressBar(
                progres,
                length(traveled_segments) / nrow(river),
                label = paste(
                    "lev=",
                    etape,
                    "seg",
                    length(traveled_segments),
                    "/",
                    nrow(river)
                )
            )
            #
            seg_poursuivis <-
                cur_seg[river[index(cur_seg), "idsegment"] %in% river$nextdownidsegment] # integer vector

            # the riversegment no longer corresponds to the line number
            # but the index will apply the same to dam and river as they have the same riversegment columns
            upst_seg <-
                merge(river[index(seg_poursuivis), ], river,
                    by.x = "idsegment", by.y =
                        "nextdownidsegment"
                )$idsegment.y
            # calculating upstream segments
            # Need to take those that are dwonstream from seg_poursuivis
            nextdownsegments <- river[index(upst_seg), "nextdownidsegment"] # integer vector
            # the impacts are the sum of current impact and impact on actual segment
            dam[index(upst_seg), "cs_height"] <-
                dam[index(upst_seg), "c_height"] +
                dam[index(nextdownsegments), "cs_height"]
            dam[index(upst_seg), "cs_nbdams"] <-
                dam[index(upst_seg), "nbdams"] +
                dam[index(nextdownsegments), "cs_nbdams"]
            if (any(is.na(dam[index(upst_seg), "cs_height"]))) {
                stop("There should be no NA value in cs_height, check")
            }
            # 		dam[index(upst_seg),"cs_score"]<-
            # 			dam[index(upst_seg),"c_score"]+
            # 			dam[index(nextdownsegments),"cs_score"]
            # enregistrement des id des segments parcours
            traveled_segments <- unique(c(traveled_segments, upst_seg))
            # bouclage
            cur_seg <- upst_seg
        } # end while
        setWinProgressBar(
            progres,
            length(traveled_segments) / nrow(river),
            label = paste(
                "lev=",
                etape,
                "seg",
                length(traveled_segments),
                "/",
                nrow(river)
            )
        )
        close(progres)
        if (length(unique(traveled_segments)) != nrow(river)) {
            warning("All riversegments were not traveled check map")
        }
        object@datadam <- dam
        object@traveled_segments <- traveled_segments
        if (finalmap) {
            shp <-
                merge(object@shp, dam[, c("idsegment", "cs_height", "cs_nbdams")],
                    by =
                        "idsegment"
                )
            layout(matrix(1:2, ncol = 2, nrow = 2))
            plot(shp[c("cs_height", "cs_nbdams")], breaks = "hclust")
            sf.colors(10)
        }
        return(object)
    }
)

#' Method to calculate variables related to dams with the Dam database using table merging segments and downstream segments
#' this method should write into the database the following columns
#' @param predicted_height a dataset with height (whether predicted or actual) and a column is_height_predicted
#' @param year a selected year to compute the cumulated impact
#' @param sps a given species that will be evaluated
#' @param co_atg reduction factor applied to the structure's height when there is functional pass h=h*co_atg, 1 no effect of pass, 0 full reduction of height when pass
#' nbdams : the number of dam of the riversegment
#' cs_nbdams : the number of dams cumulated from the sea included those within the riversegment
#' c_height  : the cumulated heigth of dams within the riversegment
#' cs_height  : the cumulated heigth of dams from the sea including those within the riversegment
#' c_score : the cumulated score of dams within the riversegment
#' cs_score the cumulated score of dams from the sea including those within the riversegment
#' @returnType Object of class BaseEdaRios#'
#' @return BaseEdaRios
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#'  pour la debug
#' object <-dam_rios_p; predicted_height <- rrp; year <- 2018; sps <- "alose";

#' this method is used in analyseRiosDams
#' Vilaine 234706
setMethod(
    "cumulated_dam_impact2",
    signature = signature("BaseEdaRiosRiversegmentsDam"),
    definition = function(object,
                          predicted_height,
                          year,
                          sps,
                          pass. = object@dbeel_view_pass,
                          var = c(
                              "cumnbdam", "cs_height_10_n",
                              "cs_height_08_n", "cs_height_09_n", "cs_height_11_n", "cs_height_12_n",
                              "cs_height_13_n", "cs_height_14_n", "cs_height_15_n",
                              "cumnbdamp", "cs_height_10_p", "cs_height_08_p", "cs_height_09_p", "cs_height_11_p",
                              "cs_height_12_p", "cs_height_13_p", "cs_height_14_p", "cs_height_15_p",
                              "cs_height_10_pps", "cs_height_08_pps", "cs_height_09_pps", "cs_height_11_pps",
                              "cs_height_11_pps", "cs_height_12_pps", "cs_height_13_pps", "cs_height_14_pps", "cs_height_15_pps",
                              "cs_height_10_ps", "cs_height_08_ps", "cs_height_09_ps", "cs_height_11_ps",
                              "cs_height_11_ps", "cs_height_12_ps", "cs_height_13_ps", "cs_height_14_ps", "cs_height_15_ps",
                              "cs_height_10_ppass1", "cs_height_10_ppass0",
                              "cs_height_10_pscore1", "cs_height_10_pscore0", "cs_height_10_pass1",
                              "cs_height_10_pass0", "cs_height_10_score1", "cs_height_10_score0",
                              "cs_height_10_inc", "cs_height_10_red", "cs_height_10_0",
                              "cs_height_10_co60", "cs_height_10_co30", "cs_height_10_co80",
                              "cs_height_10_co10", "cs_height_10_co0", "cs_height_10_pco60",
                              "cs_height_10_pco30", "cs_height_10_pco80", "cs_height_10_pco10",
                              "cs_height_10_pco0",
                              "cs_height_08_co60", "cs_height_08_co30", "cs_height_08_co80",
                              "cs_height_08_co10", "cs_height_08_co0", "cs_height_08_pco60",
                              "cs_height_08_pco30", "cs_height_08_pco80", "cs_height_08_pco10",
                              "cs_height_08_pco0",
                              "cs_height_09_co60", "cs_height_09_co30", "cs_height_09_co80",
                              "cs_height_09_co10", "cs_height_09_co0", "cs_height_09_pco60",
                              "cs_height_09_pco30", "cs_height_09_pco80", "cs_height_09_pco10",
                              "cs_height_09_pco0",
                              "cs_height_11_co60", "cs_height_11_co30", "cs_height_11_co80",
                              "cs_height_11_co10", "cs_height_11_co0", "cs_height_11_pco60",
                              "cs_height_11_pco30", "cs_height_11_pco80", "cs_height_11_pco10",
                              "cs_height_11_pco0",
                              "cs_height_12_co60", "cs_height_12_co30", "cs_height_12_co80",
                              "cs_height_12_co10", "cs_height_12_co0", "cs_height_12_pco60",
                              "cs_height_12_pco30", "cs_height_12_pco80", "cs_height_12_pco10",
                              "cs_height_12_pco0",
                              "cs_height_13_co60", "cs_height_13_co30", "cs_height_13_co80",
                              "cs_height_13_co10", "cs_height_13_co0", "cs_height_13_pco60",
                              "cs_height_13_pco30", "cs_height_13_pco80", "cs_height_13_pco10",
                              "cs_height_13_pco0",
                              "cs_height_14_co60", "cs_height_14_co30", "cs_height_14_co80",
                              "cs_height_14_co10", "cs_height_14_co0", "cs_height_14_pco60",
                              "cs_height_14_pco30", "cs_height_14_pco80", "cs_height_14_pco10",
                              "cs_height_14_pco0",
                              "cs_height_15_co60", "cs_height_15_co30", "cs_height_15_co80",
                              "cs_height_15_co10", "cs_height_15_co0", "cs_height_15_pco60",
                              "cs_height_15_pco30", "cs_height_15_pco80", "cs_height_15_pco10",
                              "cs_height_15_pco0"
                          )) {
        # the predictions have been calculated with a glm model see Dams.Rmd
        cat(sprintf("calculations for year %s \n---------------------------\n", year))
        if (!all(c("id_original", "is_height_predicted", "hpred") %in% colnames(predicted_height))) {
            stop(
                "Invalid colnames for predicted height, should be c('id_original','is_height_predicted','hpred')"
            )
        }
        if ("is_height_predicted" %in% colnames(object@datadam)) {
            object@datadam <- object@datadam %>% select(-is_height_predicted)
        }
        if ("hpred" %in% colnames(object@datadam)) {
            object@datadam <- object@datadam %>% select(-hpred)
        }
        if (nrow(object@dam_rn_dwn == 0)) {
            warnings(
                "nrow(object@dam_rn_dwn)=0 this is unexpected and shouldn't happen, you should use loaddb2"
            )
        }
        # if we re-run the model, the columns of cumulated height are already
        # here.

        object@data <- object@data %>% select(-any_of(var))


        # Etant donné que les scores ICE et BDOE sont codés différement on décide de
        # transformer les 6 scores BDOE en codage ICE (qui comporte 4 scores). Ainsi, les
        # cas 0 "Absence d'obstacle" et 1 "Franchissable sans difficulté apparente" dans
        # BDOE ont été regroupés en 4 "Barrière franchissable à impact limité", et les cas
        # 3 "Difficilement franchissable" et 4 "Très difficilement franchissable" ont été
        # regroupés en 2 "Barrière partielle à impact majeur".
        # score_homogene = 1 THEN 'Barrière totale'
        # score_homogene = 2 then 'Barrière partielle à impact majeur'
        # score_homogene = 3 THEN 'Barrière partielle à impact significatif'
        # score_homogene = 4 THEN 'Barrière franchissable à impact limité'
        # Laetitia baisse la hauteur des ouvrages si ils ont un impact faible
        coeff_reduct <- data.frame(
            "score" = c(4, 3, 2, 1),
            "coeff" = c(0, 0.33, 0.66, 1)
        )
        # Marion augmente la hauteur des barrages si ils ont un impact fort
        coeff_increase <- data.frame(
            "score" = c(4, 3, 2, 1),
            "coeff" = c(0, 1, 1.5, 2)
        )
        # Cédric met à zéro uniquement les ouvrages entièrement franchissable
        coeff_remove_score0 <- data.frame(
            "score" = c(4, 3, 2, 1),
            "coeff" = c(0, 1, 1, 1)
        )
        # sans ne fait rien
        coeff_none <- data.frame(
            "score" = c(4, 3, 2, 1),
            "coeff" = c(1, 1, 1, 1)
        )

        # I use a left join but will have some missing values
        dams <- dplyr::left_join(object@datadam, predicted_height %>% select(-id_original), by = "ob_id") # 27265

        # belleville : op_id=3ebf4db1-3a67-4191-ae6d-4185259c967d
        # object@datadam[object@datadam$op_id=='3ebf4db1-3a67-4191-ae6d-4185259c967d',]
        # dam <- dams[dams$op_id=='3ebf4db1-3a67-4191-ae6d-4185259c967d',]
        # selecting dams for a given year
        # within prend les valeurs comprises dans l'intervalle.
        # on ajoute une clause different ob_ending_data pour avoir un
        # intervalle du type [ )  [début, fin[

        dams <- dams %>%
            filter(strptime(str_c(year, "-01-01"), format = "%Y-%m-%d")
            %within% interval(start = as.POSIXlt(ob_starting_date), end = as.POSIXlt(ob_ending_date)) &
                (strptime(str_c(year, "-01-01"), format = "%Y-%m-%d") != as.POSIXlt(ob_ending_date))) # 26226


        dams <- dams %>% filter(is.na(op_op_id)) # 24641
        # remove penstock pipes from dataset
        dams <-
            dams %>% filter(dams$obstruction_type_code != "PP" | is.na(dams$obstruction_type_code)) #  24641



        # dams %>% filter(dams$id_original == 'ROE58432')

        # view -> object@dbeel_view_pass
        pass <- pass. %>%
            filter(species == sps) %>%
            select(ob_id, species, gre_id, fpi_id, po_presence_pass, date_passe)
        # pass[pass$op_id=='3ebf4db1-3a67-4191-ae6d-4185259c967d',]


        dams <-
            dplyr::left_join(dams, pass, by = "ob_id") # 55905 (sans filtre species)/ 24682 saumon
        dams$species[is.na(dams$species)] <- sps
        dams$po_presence_pass[is.na(dams$po_presence_pass)] <- FALSE

        # Doublons indifférentiables mis à part pour po_presence_pass



        score <- object@dbeel_view_score %>%
            select(ob_id, species, score_homogene, date_releve, libelle_score, source_note) # 55905 (sans filtre species)/ 24682 saumon


        dams <-
            dplyr::left_join(dams, score %>% filter(species == sps), by = c("ob_id", "species")) # 24682 saumon



        # Join with all downstream dams
        dams <-
            dplyr::inner_join(dams, object@dam_rn_dwn, by = "op_id", relationship = "many-to-many") # 1489889

        h <- dams$po_obstruction_height
        hp <- dams$hpred
        ## country <- dams$country
        type <- dams$obstruction_type_code




        # the function takes as crossable by default, the levels 0 no impact and 1 minor impact for
        # the 5 scale score, and LO (low 3 scales) and LI (limited from ICE) impacts


        #############################
        # Transforming data
        ###############################

        # passonly=1 takes only those dams that have a pass to calculate the cumulated sum
        # passonly=0 takes only the dams without pass to calculate the cumulated sum
        # scoreonly=1 takes only the dams with score to calculate the cumulated sum
        # scoreonly=0 takes only the dams without score to calculate the cumulated sum
        # scorelonly=NULL ignore this argument calculate for all values
        # passonly= NULL ignore this argument calculate for all values
        # vectorscore_homo = scores homogènes
        fntrans <- function(h,
                            conformite_montaison,
                            pass_,
                            score_,
                            power = 1,
                            co_atg = 0, # coefficient par lequel on multiplie la hauteur pour la réduire si une passe est fonctionnelle
                            atg_positif = TRUE, # les ouvrages avec un atg positif sont considérés commme transparents (h à 0)
                            rm_h_pass = FALSE,
                            coeff = coeff_none, # pour les scores (quel score réduit la hauteur de quel niveau) voir ligne 966 (coef_none, coef_reduc,coef_increase...)
                            passonly = NULL,
                            scoreonly = NULL) {
            ## the_country = NULL)
            argList <- as.list(match.call(expand.dots = FALSE)[-1])
            coeffname <- deparse(lazyeval::expr_find(coeff))
            stopifnot(is.numeric(power))
            stopifnot(is.logical(rm_h_pass))
            stopifnot(class(coeff) == "data.frame")

            if (power != 1) {
                cat(str_c("Power transformation ", power, " \n"))
                if (sum(is.na(h)) > 0) {
                    cat(str_c("Transforming ", sum(is.na(h)), " NA values to zero \n"))
                    h[is.na(h)] <- 0
                }
                if (power < 0) {
                    stop("Error  power <0")
                } else {
                    h[h >= 1] <- h[h >= 1]^power
                    # no transform for <1
                }
            }
            # passes ----------------------
            if (rm_h_pass) {
                h[pass_] <- h[pass_] * co_atg
                cat(sprintf("Applying pass coefficient co_atg = %s to the height of dam (h*co_atg) to diminish the height, 1 = no effect of pass \n", co_atg))
            }
            # scores ---------------------- (default coeff_none 1,1,1,1) ne fait rien
            cat(sprintf("Using the scores coefficients from : %s \n", coeffname))
            # Utilisation du score pour changer (ou non) la hauteur de chute, dépend du tableau coeff
            nblines0 <- length(h)
            co <- data.frame("h" = h, "score" = score_) %>%
                left_join(coeff, by = "score") %>%
                pull(coeff)
            nblines1 <- length(co)
            if (nblines0 != nblines1) stop("Internal error, coeff must have repeated values, check internal code")
            co[is.na(co)] <- 1 # on change pas la hauteur des ouvrages pour lesquels on a pas de score
            h <- h * co


            # calculate only for dams (1) or without (0) pass
            if (!is.null(passonly)) {
                cat(str_c("passonly=", passonly, switch(as.character(passonly),
                    "1" = " calculating sum(h) only for dams with pass \n ",
                    "0" = " calculating sum(h) only for dams without pass\n ",
                    "bug expected you stupid \n"
                )))
                if (rm_h_pass) {
                    stop("You cannot set rm_h_pass to true if you want to calculate passonly")
                }
                if (passonly == 1) {
                    # sets to zero the dams that do not have a pass (for the calculation)
                    h[!pass_] <- NA
                } else if (passonly == 0) {
                    h[pass_] <- NA
                } else {
                    stop(
                        "When not null, argument passonly can only be 0 (cumul with no pass) or 1 cumul dams with pass"
                    )
                }
            }
            # calculate only for dams (1) or without (0) scores
            if (!is.null(scoreonly)) {
                cat("scoreonly=", scoreonly, switch(as.character(scoreonly),
                    "1" = " calculating sum(h) only for dams with score fully crossable (class 4)\n",
                    "0" = " calculating sum(h) only for dams without score fully crossable (all other class)\n",
                    "bug expected you stupid \n"
                ))
                if (scoreonly == 1) {
                    # sets to NA the dams that do not correspond to vectorscore e.g. crossable dams
                    # thus calculates the sum of "uncrossable dam" only
                    nblines0 <- length(h)
                    # we only use this with TRUE OR FALSE (in other words coeff_remove_score0)
                    co <- data.frame("h" = h, "score" = score_) %>%
                        left_join(coeff_remove_score0, by = "score") %>%
                        pull(coeff)
                    nblines1 <- length(co)
                    if (nblines0 != nblines1) stop("Internal error, coeff must have repeated values, check internal code")
                    co[is.na(co)] <- 1 # non franchissable
                    h <- h * (1 - co) # calcule la somme des ouvrages avec score (class 4)
                } else if (scoreonly == 0) {
                    nblines0 <- length(h)
                    # we only use this with TRUE OR FALSE (in other words coeff_remove_score0)
                    co <- data.frame("h" = h, "score" = score_) %>%
                        left_join(coeff_remove_score0, by = "score") %>%
                        pull(coeff)
                    nblines1 <- length(co)
                    if (nblines0 != nblines1) stop("Internal error, coeff must have repeated values, check internal code")
                    co[is.na(co)] <- 1 # on change pas la hauteur des ouvrages pour lesquels on a pas de score
                    h <- h * co
                } else {
                    stop(
                        "When not null, argument scoreonly can only be 0 (cumul with no score) or 1 cumul dams with scores"
                    )
                }
            }

            ## if (!is.null(the_country)) {
            ##   cat("country=", the_country, "\n")
            ##   cat(str_c(
            ##     "Setting ",
            ##     sum(!country == the_country, na.rm = TRUE),
            ##     " values to NA \n"
            ##   ))
            ##   h[!country == the_country] <- NA
            ##
            ## }
            cat("---------------------\n")
            return(h)
        } # end fntrans

        # this function calculates the cumulated height
        # it pass ... arguments to fntrans which does the height transformation

        fncum <-
            function(namecol,
                     rn = object@data,
                     id = dams$idsegmentsource,
                     ...) {
                cat(str_c(namecol, ": \n"))
                stopifnot(is.character(namecol))


                # h <- fntrans(h=h,pass_=pass,score_=score,power=1)
                h <- fntrans(...)

                dat <- tibble(h, id)
                sumdat <-
                    dat %>%
                    group_by(id) %>%
                    summarize(sh = sum(h, na.rm = TRUE))
                colnames(sumdat) <- c("idsegment", namecol)
                # sumdat[,namecol][is.na(sumdat[,namecol])] <- 0
                rn <- left_join(rn, sumdat, by = object@prkey)
                rn[, namecol][is.na(rn[, namecol])] <- 0
                rn$year <- year
                return(rn)
            }

        # fnnb calculates the number of dams h > 0
        # the bridges are removed from counts

        fnnb <-
            function(namecol,
                     rn = object@data,
                     id = dams$idsegmentsource,
                     ...) {
                cat(str_c(namecol, ": \n"))
                stopifnot(is.character(namecol))
                # h <- fntrans(h=h,pass_=pass,score_=score,power=1)
                h <- fntrans(...)
                dat <- tibble(h, id, type)
                sumdat <-
                    dat %>%
                    filter(!is.na(h) &
                        type != "BR") %>%
                    group_by(id) %>%
                    summarize(n = n())
                colnames(sumdat) <- c("idsegment", namecol)
                rn <- left_join(rn, sumdat, by = object@prkey)
                return(rn)
            }


        # here we define the transformation we want to see
        # cs_height, no pass, no score, no prediction, no power

        if ("cumnbdam" %in% var) {
            object@data <- fnnb(
                namecol = "cumnbdam",
                rn = object@data,
                h = h,
                pass_ = dams$po_presence_pass,
                score_ = dams$score_homogene
            )
        }

        if ("cs_height_10_n" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_n",
                    rn = object@data,
                    h = h,
                    power = 1,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_08_n" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_08_n",
                    rn = object@data,
                    h = h,
                    power = 0.8,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }



        if ("cs_height_09_n" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_09_n",
                    rn = object@data,
                    h = h,
                    power = 0.9,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }


        if ("cs_height_11_n" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_11_n",
                    rn = object@data,
                    h = h,
                    power = 1.1,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_12_n" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_12_n",
                    rn = object@data,
                    h = h,
                    power = 1.2,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene,
                )
        }

        if ("cs_height_13_n" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_13_n",
                    rn = object@data,
                    h = h,
                    power = 1.3,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }


        if ("cs_height_14_n" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_14_n",
                    rn = object@data,
                    h = h,
                    power = 1.4,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_15_n" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_15_n",
                    rn = object@data,
                    h = h,
                    power = 1.5,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        # predicted height when missing (some values lost in the left join during, corresponds to segments not
        # in parcours downstream


        if ("cumnbdamp" %in% var) {
            object@data <- fnnb(
                namecol = "cumnbdamp",
                rn = object@data,
                h = hp,
                pass_ = dams$po_presence_pass,
                score_ = dams$score_homogene
            )
        }


        if ("cs_height_10_p" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_p",
                    rn = object@data,
                    h = hp,
                    power = 1,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }


        if ("cs_height_08_p" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_08_p",
                    rn = object@data,
                    h = hp,
                    power = 0.8,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_09_p" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_09_p",
                    rn = object@data,
                    h = hp,
                    power = 0.9,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }


        if ("cs_height_11_p" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_11_p",
                    rn = object@data,
                    h = hp,
                    power = 1.1,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_12_p" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_12_p",
                    rn = object@data,
                    h = hp,
                    power = 1.2,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene,
                )
        }

        if ("cs_height_13_p" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_13_p",
                    rn = object@data,
                    h = hp,
                    power = 1.3,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }


        if ("cs_height_14_p" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_14_p",
                    rn = object@data,
                    h = hp,
                    power = 1.4,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_15_p" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_15_p",
                    rn = object@data,
                    h = hp,
                    power = 1.5,
                    rm_h_pass = FALSE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        # predicted height and pass and score
        if ("cs_height_10_pps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_pps",
                    rn = object@data,
                    h = hp,
                    power = 1,
                    rm_h_pass = TRUE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        #          filtre <- dams$score_homogene==4 & !is.na(dams$score_homogene) & !dams$po_presence_pass
        #          fntrans(
        #
        #              h = hp[filtre],
        #              atg = dams$ouv_avis_tech_global_id[filtre],
        #              power = 1,
        #              rm_h_pass = TRUE,
        #              pass_ = dams$po_presence_pass[filtre],
        #              score_ = dams$score_homogene[filtre]
        #          )
        if ("cs_height_08_pps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_08_pps",
                    rn = object@data,
                    h = hp,
                    power = 0.8,
                    rm_h_pass = TRUE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_09_pps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_09_pps",
                    rn = object@data,
                    h = hp,
                    power = 0.9,
                    rm_h_pass = TRUE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_11_pps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_11_pps",
                    rn = object@data,
                    h = hp,
                    power = 1.1,
                    rm_h_pass = TRUE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_12_pps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_12_pps",
                    rn = object@data,
                    h = hp,
                    power = 1.2,
                    rm_h_pass = TRUE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_13_pps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_13_pps",
                    rn = object@data,
                    h = hp,
                    power = 1.3,
                    rm_h_pass = TRUE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_14_pps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_14_pps",
                    rn = object@data,
                    h = hp,
                    power = 1.4,
                    rm_h_pass = TRUE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_15_pps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_15_pps",
                    rn = object@data,
                    h = hp,
                    power = 1.5,
                    rm_h_pass = TRUE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        # predicted height and score
        if ("cs_height_10_ps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_ps",
                    rn = object@data,
                    h = hp,
                    power = 1,
                    rm_h_pass = FALSE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_08_ps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_08_ps",
                    rn = object@data,
                    h = hp,
                    power = 0.8,
                    rm_h_pass = FALSE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_09_ps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_09_ps",
                    rn = object@data,
                    h = hp,
                    power = 0.9,
                    rm_h_pass = FALSE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_11_ps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_11_ps",
                    rn = object@data,
                    h = hp,
                    power = 1.1,
                    rm_h_pass = FALSE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_12_ps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_12_ps",
                    rn = object@data,
                    h = hp,
                    power = 1.2,
                    rm_h_pass = FALSE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_13_ps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_13_ps",
                    rn = object@data,
                    h = hp,
                    power = 1.3,
                    rm_h_pass = FALSE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_14_ps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_14_ps",
                    rn = object@data,
                    h = hp,
                    power = 1.4,
                    rm_h_pass = FALSE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        if ("cs_height_15_ps" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_15_ps",
                    rn = object@data,
                    h = hp,
                    power = 1.5,
                    rm_h_pass = FALSE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }


        # calculate only the sum for dams with pass or without pass
        if ("cs_height_10_ppass1" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_ppass1",
                    rn = object@data,
                    h = hp,
                    power = 1,
                    passonly = 1,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_ppass0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_ppass0",
                    rn = object@data,
                    h = hp,
                    power = 1,
                    passonly = 0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_pscore1" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_pscore1",
                    rn = object@data,
                    h = hp,
                    power = 1,
                    scoreonly = 1,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_pscore0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_pscore0",
                    rn = object@data,
                    h = hp,
                    power = 1,
                    scoreonly = 0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_pass1" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_pass1",
                    rn = object@data,
                    h = h,
                    power = 1,
                    passonly = 1,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_pass0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_pass0",
                    rn = object@data,
                    h = h,
                    power = 1,
                    passonly = 0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_score1" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_score1",
                    rn = object@data,
                    h = h,
                    power = 1,
                    scoreonly = 1,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_score0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_score0",
                    rn = object@data,
                    h = h,
                    power = 1,
                    scoreonly = 0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_inc" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_inc",
                    rn = object@data,
                    h = h,
                    power = 1,
                    rm_h_pass = TRUE,
                    coeff = coeff_increase, # methode marion qui déteste les ouvrages
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_red" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_red",
                    rn = object@data,
                    h = h,
                    power = 1,
                    rm_h_pass = TRUE,
                    coeff = coeff_reduct, # coeff Laetitia qui aime les ouvrages
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_0",
                    rn = object@data,
                    h = h,
                    power = 1,
                    rm_h_pass = TRUE,
                    coeff = coeff_remove_score0,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        # calculate height with a reducing factor when atg is positive or when a pass is present
        ## power 1
        if ("cs_height_10_co60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_co60",
                    rn = object@data,
                    h = h,
                    power = 1,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_co30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_co30",
                    rn = object@data,
                    h = h,
                    power = 1,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_co80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_co80",
                    rn = object@data,
                    h = h,
                    power = 1,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_co10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_co10",
                    rn = object@data,
                    h = h,
                    power = 1,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_co0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_co0",
                    rn = object@data,
                    h = h,
                    power = 1,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        ## power 0.8
        if ("cs_height_08_co60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_08_co60",
                    rn = object@data,
                    h = h,
                    power = 0.8,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_08_co30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_08_co30",
                    rn = object@data,
                    h = h,
                    power = 0.8,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_08_co80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_08_co80",
                    rn = object@data,
                    h = h,
                    power = 0.8,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_08_co10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_08_co10",
                    rn = object@data,
                    h = h,
                    power = 0.8,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_08_co0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_08_co0",
                    rn = object@data,
                    h = h,
                    power = 0.8,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        ## power 0.9
        if ("cs_height_09_co60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_09_co60",
                    rn = object@data,
                    h = h,
                    power = 0.9,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_09_co30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_09_co30",
                    rn = object@data,
                    h = h,
                    power = 0.9,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_09_co80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_09_co80",
                    rn = object@data,
                    h = h,
                    power = 0.9,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_09_co10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_09_co10",
                    rn = object@data,
                    h = h,
                    power = 0.9,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_09_co0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_09_co0",
                    rn = object@data,
                    h = h,
                    power = 0.9,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        ## power 1.1
        if ("cs_height_11_co60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_11_co60",
                    rn = object@data,
                    h = h,
                    power = 1.1,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_11_co30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_11_co30",
                    rn = object@data,
                    h = h,
                    power = 1.1,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_11_co80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_11_co80",
                    rn = object@data,
                    h = h,
                    power = 1.1,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_11_co10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_11_co10",
                    rn = object@data,
                    h = h,
                    power = 1.1,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_11_co0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_11_co0",
                    rn = object@data,
                    h = h,
                    power = 1.1,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        ## power 1.2
        if ("cs_height_12_co60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_12_co60",
                    rn = object@data,
                    h = h,
                    power = 1.2,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_12_co30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_12_co30",
                    rn = object@data,
                    h = h,
                    power = 1.2,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_12_co80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_12_co80",
                    rn = object@data,
                    h = h,
                    power = 1.2,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_12_co10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_12_co10",
                    rn = object@data,
                    h = h,
                    power = 1.2,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_12_co0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_12_co0",
                    rn = object@data,
                    h = h,
                    power = 1.2,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        ## power 1.3
        if ("cs_height_13_co60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_13_co60",
                    rn = object@data,
                    h = h,
                    power = 1.3,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_13_co30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_13_co30",
                    rn = object@data,
                    h = h,
                    power = 1.3,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_13_co80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_13_co80",
                    rn = object@data,
                    h = h,
                    power = 1.3,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_13_co10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_13_co10",
                    rn = object@data,
                    h = h,
                    power = 1.3,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_13_co0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_13_co0",
                    rn = object@data,
                    h = h,
                    power = 1.3,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        ## power 1.4
        if ("cs_height_14_co60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_14_co60",
                    rn = object@data,
                    h = h,
                    power = 1.4,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_14_co30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_14_co30",
                    rn = object@data,
                    h = h,
                    power = 1.4,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_14_co80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_14_co80",
                    rn = object@data,
                    h = h,
                    power = 1.4,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_14_co10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_14_co10",
                    rn = object@data,
                    h = h,
                    power = 1.4,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_14_co0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_14_co0",
                    rn = object@data,
                    h = h,
                    power = 1.4,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        ## power 1.5
        if ("cs_height_15_co60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_15_co60",
                    rn = object@data,
                    h = h,
                    power = 1.5,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_15_co30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_15_co30",
                    rn = object@data,
                    h = h,
                    power = 1.5,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_15_co80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_15_co80",
                    rn = object@data,
                    h = h,
                    power = 1.5,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_15_co10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_15_co10",
                    rn = object@data,
                    h = h,
                    power = 1.5,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_15_co0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_15_co0",
                    rn = object@data,
                    h = h,
                    power = 1.5,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        ## power 1 with predicted values
        if ("cs_height_10_pco60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_pco60",
                    rn = object@data,
                    h = hp,
                    power = 1,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_pco30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_pco30",
                    rn = object@data,
                    h = hp,
                    power = 1,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_pco80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_pco80",
                    rn = object@data,
                    h = hp,
                    power = 1,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_pco10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_pco10",
                    rn = object@data,
                    h = hp,
                    power = 1,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_10_pco0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_10_pco0",
                    rn = object@data,
                    h = hp,
                    power = 1,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        ## power 0.8 with predicted values
        if ("cs_height_08_pco60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_08_pco60",
                    rn = object@data,
                    h = hp,
                    power = 0.8,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_08_pco30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_08_pco30",
                    rn = object@data,
                    h = hp,
                    power = 0.8,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_08_pco80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_08_pco80",
                    rn = object@data,
                    h = hp,
                    power = 0.8,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_08_pco10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_08_pco10",
                    rn = object@data,
                    h = hp,
                    power = 0.8,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_08_pco0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_08_pco0",
                    rn = object@data,
                    h = hp,
                    power = 0.8,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        ## power 0.9 with predicted values
        if ("cs_height_09_pco60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_09_pco60",
                    rn = object@data,
                    h = hp,
                    power = 0.9,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_09_pco30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_09_pco30",
                    rn = object@data,
                    h = hp,
                    power = 0.9,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_09_pco80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_09_pco80",
                    rn = object@data,
                    h = hp,
                    power = 0.9,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_09_pco10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_09_pco10",
                    rn = object@data,
                    h = hp,
                    power = 0.9,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_09_pco0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_09_pco0",
                    rn = object@data,
                    h = hp,
                    power = 0.9,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        ## power 1.1 with predicted values
        if ("cs_height_11_pco60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_11_pco60",
                    rn = object@data,
                    h = hp,
                    power = 1.1,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_11_pco30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_11_pco30",
                    rn = object@data,
                    h = hp,
                    power = 1.1,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_11_pco80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_11_pco80",
                    rn = object@data,
                    h = hp,
                    power = 1.1,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_11_pco10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_11_pco10",
                    rn = object@data,
                    h = hp,
                    power = 1.1,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_11_pco0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_11_pco0",
                    rn = object@data,
                    h = hp,
                    power = 1.1,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        ## power 1.2 with predicted values
        if ("cs_height_12_pco60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_12_pco60",
                    rn = object@data,
                    h = hp,
                    power = 1.2,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_12_pco30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_12_pco30",
                    rn = object@data,
                    h = hp,
                    power = 1.2,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_12_pco80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_12_pco80",
                    rn = object@data,
                    h = hp,
                    power = 1.2,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_12_pco10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_12_pco10",
                    rn = object@data,
                    h = hp,
                    power = 1.2,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_12_pco0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_12_pco0",
                    rn = object@data,
                    h = hp,
                    power = 1.2,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }

        ## power 1.3 with predicted values
        if ("cs_height_13_pco60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_13_pco60",
                    rn = object@data,
                    h = hp,
                    power = 1.3,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_13_pco30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_13_pco30",
                    rn = object@data,
                    h = hp,
                    power = 1.3,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_13_pco80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_13_pco80",
                    rn = object@data,
                    h = hp,
                    power = 1.3,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_13_pco10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_13_pco10",
                    rn = object@data,
                    h = hp,
                    power = 1.3,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_13_pco0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_13_pco0",
                    rn = object@data,
                    h = hp,
                    power = 1.3,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        ## power 1.4 with predicted values
        if ("cs_height_14_pco60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_14_pco60",
                    rn = object@data,
                    h = hp,
                    power = 1.4,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_14_pco30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_14_pco30",
                    rn = object@data,
                    h = hp,
                    power = 1.4,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_14_pco80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_14_pco80",
                    rn = object@data,
                    h = hp,
                    power = 1.4,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_14_pco10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_14_pco10",
                    rn = object@data,
                    h = hp,
                    power = 1.4,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_14_pco0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_14_pco0",
                    rn = object@data,
                    h = hp,
                    power = 1.4,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        ## power 1.5 with predicted values
        if ("cs_height_15_pco60" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_15_pco60",
                    rn = object@data,
                    h = hp,
                    power = 1.5,
                    co_atg = 0.6,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_15_pco30" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_15_pco30",
                    rn = object@data,
                    h = hp,
                    power = 1.5,
                    co_atg = 0.3,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_15_pco80" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_15_pco80",
                    rn = object@data,
                    h = hp,
                    power = 1.5,
                    co_atg = 0.8,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_15_pco10" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_15_pco10",
                    rn = object@data,
                    h = hp,
                    power = 1.5,
                    co_atg = 0.1,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }
        if ("cs_height_15_pco0" %in% var) {
            object@data <-
                fncum(
                    namecol = "cs_height_15_pco0",
                    rn = object@data,
                    h = hp,
                    power = 1.5,
                    co_atg = 0,
                    rm_h_pass = TRUE,
                    pass_ = dams$po_presence_pass,
                    score_ = dams$score_homogene
                )
        }


        # calculate only the sum for dams without pass
        return(object)
    }
)


# object<-dam_rios_p;column = "cs_height_10_n";interval="(2019,2022]"
#' @param palette either viridis or a scale_color_brewer(palette=palette)
setMethod(
    "map",
    signature = signature("BaseEdaRiosRiversegmentsDam"),
    definition = function(object,
                          column = "cs_height_10_n",
                          .interval = "(2019,2022]",
                          output = "leaflet") {
        # plot(st_geometry(object@shp),col="blue")
        # plot(st_geometry(object@shpdam),col="black",add=TRUE)
        if (!is.character(column)) {
            stop("column should be a character")
        }

        shp <- sf::st_transform(object@shp, 4326)
        shp <- inner_join(shp, object@data[, c(column, "interval", "idsegment")]) %>%
            dplyr::filter(interval == .interval)


        shpdam <- sf::st_transform(object@shpdam, 4326)
        coords <- st_coordinates(shpdam)
        #    shpdam <- shpdam[coords[, 1] > bbox["xmin"] &
        #                       coords[, 1] < bbox$xmax &
        #                       coords[, 2] > bbox$ymin &
        #                       coords[, 2] < bbox$ymax ,]
        coords <- st_coordinates(shpdam) # once again
        shp[[column]][is.na(shp[[column]])] <- 0
        bins <- c(0, 5, 10, 15, 20, 25, 50, 100, 200, 300, Inf)
        pal <- leaflet::colorBin(
            palette = "YlOrRd",
            domain = shp[[column]],
            bins = bins
        )
        # factpal <- leaflet::colorFactor(viridis::plasma(n=4), object@score_homogene))
        if (output == "leaflet") {
            l <- leaflet::leaflet(shp) %>%
                leaflet::addScaleBar(options = leaflet::scaleBarOptions(imperial = FALSE)) %>%
                leaflet::addTiles() %>%
                leaflet::addPolylines(
                    weight = 3,
                    opacity = 0.8,
                    fillOpacity = 0.9,
                    color = ~ pal(shp[[column]])
                ) %>%
                leaflet::addLegend("bottomleft",
                    pal = pal,
                    values = ~ pal(shp[[column]]),
                    title = "Hauteurs cumulées (en m)",
                    opacity = 1
                )
            return(l)
        } else if (output == "ggplot2") {
            g <- ggplot() +
                #            geom_sf(
                #                col = "white",
                #                data = shp,
                #                lwd = 0.1,
                #                alpha = 1,
                #                inherit.aes = FALSE
                #            ) +
                geom_sf(
                    aes(col = .data[[column]]),
                    data = shp
                )
            return(g)
        }
    }
)

# DEPRECATED USE POSTGRES see damsSPPT.Rmd
#' import_column adds the value of column in the dataframe, these columns have to exist there
#' the table name will be country.rnadam
#' this function will write the data in the appropriate schema : spain, portugal or france using slot schema
#' @return nothing
#' @param columns (character) character name of the columns to update
#' @author cedric
#' @export
# columns=c("cs_height", "cs_nbdams")
# columnsbase = c("cumnbdam","cumheightdam")

# setMethod("import_column",signature=signature("BaseEdaRiosRiversegmentsDam"),
# 		definition=function(object, columns, columnsbase, ask=TRUE,...) {
# 			if (any(class(columns)!="character")) stop ("columns must be a character")
# 			if (any(class(columnsbase)!="character")) stop ("columnsbase must be a character")
# 			if (nrow(object@data)==0) stop ("No data in object@data, did you run the calculations ?")
# 			if (!all(columns%in%names(object@data))) stop( paste("column(s)",columns[!columns%in%names(object@data)],"are not in the object@datadam"))
# 			if (length(columns)!=length(columnsbase)) stop("Different length of columns and columnbase vectors")
# 			###########################
# 			# initialize
# 			###########################
# 			pool <- pool::dbPool(drv = dbDriver("PostgreSQL"),
# 					dbname=options("sqldf.RPostgreSQL.dbname")[[1]],
# 					host=options("sqldf.RPostgreSQL.host")[[1]],
# 					user= options("sqldf.RPostgreSQL.user")[[1]],
# 					password= passwordlocal)
#
#
#
# 			###########################
# 			# confirmDialog function
# 			###########################
#
# 			confirmDialog <- function(message, handlerok=NULL,handlercancel=NULL) {
# 				window <-gwindow("Confirmation",height=7)
# 				group <- ggroup(container = window)
# 				gimage("info", dirname="stock", size="dialog", container=group)
# 				## A group for the message and buttons
# 				inner.group <- ggroup(horizontal=FALSE, container = group)
# 				glabel(message, container=inner.group, expand=TRUE)
# 				## A group to organize the buttons
# 				button.group <- ggroup(container = inner.group)
# 				## Push buttons to right
# 				addSpring(button.group)
# 				gbutton("ok", handler=handlerok, container=button.group)
# 				gbutton("cancel", handler = handlercancel,container=button.group)
# 				return()
# 			}
#
# 			###########################
# 			# test_column function
# 			###########################
# 			testcolumn= function(){
# 				requete <- new("RequeteODBC")
# 				requete@baseODBC <- get(object@baseODBC)
# 				requete@sql <- paste0("SELECT * FROM ",object@schema,".rnadam", " limit 1")
# 				requete <- connect(requete)
# 				data <- requete@query
# 				if (!all(columnsbase %in% colnames(data))) cat("column", columnsbase[!columnsbase %in% colnames(data)], " is missing \n")
# 				return(all(columnsbase %in% colnames(data)))
# 			}
#
# 			###########################
# 			# fill_column function
# 			###########################
#
# 			fill_column=function(){
# 				# initial checks
# 				con <- poolCheckout(pool)
# 				# tableau des donnes de barrage par riversegment :
# 				datadam <- object@data
# 				key <- object@prkey
# 				datadam <- datadam[,c(key,columns)]
#
#
# 				cat("ecriture dans la base\n")
# 				t1<-Sys.time()
# 				UPDATE <- glue::glue_sql("UPDATE ",object@schema,".rnadam",.con=con)
# 				WHERE <-  glue::glue_sql(" WHERE ",key," = rnadam.{`key`}",.con=con)
#
# 				progres <- winProgressBar(title = "database insertion",
# 						label = paste("progression",
# 								min = 0,
# 								max = 1),
# 						initial = 0,
# 						width = 400)
# 				error=list()
# 				lapply(seq_len(nrow(datadam)), function(i) {
# 							setWinProgressBar(progres,
# 									i/nrow(datadam))
# 							#
# 							id = datadam[i,key]
# 							value = datadam[i,columns]
# 							value[is.na(value)]<-'NULL'
# 							# glue sql will use arguments tbl, col, value and id
# 							query <- glue::glue_sql(UPDATE,
# 									" SET ({`columnsbase`*})=({value*})",
# 									" WHERE ",key," = {id}",
# 									.con = con)
# 							tryCatch({
# 										dbExecute(con, sqlInterpolate(ANSI(), query))
# 									}, error = function(e) {
# 										error[i] <<- e
# 									})
# 						})
# 				# below sqldf does not works
#
# 				poolReturn(con)
# 				print(Sys.time()-t1)
# 				close(progres)
# 				return(error)
# 			}
# 			###################################
## main part of the function below
# 			##################################
# 			res <- testcolumn()
## if true all columns in
# 			if (res) {
# 				if(ask){
# 					confirmDialog(
# 							paste("Columns",paste(columns,collapse=","),
# 									"will replace",
# 									paste(columnsbase,collapse=","), "for id of table, confirm ?"),
# 							handlerok <- function(h,...){
# 								error<-fill_column() # called as it has been chosen to "replace the table"
# 								cat(unlist(lapply(error,function(X)X[X!=1])))
# 								poolClose(pool)
# 								dispose(h$obj)
# 							},
# 							handlercancel<-function(h,...){
# 								dispose(h$obj)
# 								poolClose(pool)
# 							}
# 					)
# 				}	else { # the user don't want to ask before filling in the column
# 					error<-fill_column()
# 					cat(unlist(lapply(error,function(X)X[X!=1])))
# 					poolClose(pool)
# 					dispose(h$obj)
# 				}
# 			} else {
# 				cat("You have to create the column with sqldf")
# 			}
# 			return(invisible(NULL))
# 		})


doall <-
    function(zonegeo,
             emu,
             basin,
             nstep = 100,
             frontier = FALSE,
             mapleaflet = TRUE,
             sleep = 0) {
        joinschema <- tolower(zonegeo)
        dam_rios <- new(
            "BaseEdaRiosRiversegmentsDam",
            baseODBC = "baseODBCrios",
            # must be set in init length 1
            schema = "dbeel_rivers",
            table = "rn",
            joinschema = joinschema,
            jointable = "join_obstruction_rn",
            zonegeo = zonegeo,
            emu = emu,
            basin = basin,
            prkey = "idsegment"
        )
        dam_rios <- loaddb(dam_rios)
        dam_rios <- loadshp(dam_rios)
        dam_rios <-
            cumulated_dam_impact(
                dam_rios,
                plot = TRUE,
                nstep = nstep,
                sleep = sleep,
                frontier = frontier,
                finalmap = mapleaflet,
                columns = c("cs_height", "cs_nbdams"),
                columnsbase = c("cumheightdam", "cumnbdam")
            )
        if (mapleaflet) {
            map(dam_rios)
        } # will plot in plot and using leaflet
        import_column(
            dam_rios,
            columns = c("cs_height", "cs_nbdams"),
            columnsbase = c("cumheightdam", "cumnbdam"),
            ask = TRUE
        )
    }
