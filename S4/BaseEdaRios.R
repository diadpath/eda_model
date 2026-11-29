

#' @title BaseEdaRios class
#' @note daughter class for working with the RHT database
#' I'm obliged to initialize the shp with a system file of class shp otherwise setas does not work !!
#' @author Celine Jouanin, C?dric Briand
#' @slot data="data.frame" inherited from BaseEda
#' @slot baseODBC="character" inherited from BaseEda
#' @slot table the name of the table to load inherited from BaseEda
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot schema="character" the schema name of the table inherited from BaseEda
#' @slot jointable="character" the table to join with the Rios (projection of points on rn)
#' @slot joinschema="character" the schema to join with the Rios (projection of points on rn)
#' @slot zonegeo "character" the area of the ccm selected for the analysis (should contain all sea outlets (wso_id corresponding to the area)
#' @slot emu A vector of EMU
#' @slot basin A vector of basins
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot traveled_segments the vector of all segments traveled when getting upstream in the rivers

#' @example object=new("BaseEdaRios")
setClass(
    Class = "BaseEdaRios",
    representation = representation(
        zonegeo = "character",
        emu = "character",
        basin = "character",
        joinschema = "character",
        jointable = "character",
        traveled_segments = "vector",
        shp = "ANY"
    ) ,
    prototype = prototype(
        zonegeo = "France",
        emu = vector(mode = "character"),
        basin = vector(mode = "character"),
        joinschema = "character",
        jointable = "character",
        traveled_segments = vector()
    ),
    contains = "BaseEda"
)

#' @example object=new("BaseEdaRios")
#'  je comprends pas pourquoi dans initialize il ne passe pas les arguments de new
setMethod("initialize", "BaseEdaRios",
    function(.Object,
        zonegeo = as.character(NULL) ,
        emu = as.character(NULL),
        basin = as.character(NULL),
        prkey = as.character(NULL),
        ...) {
      #browser()
      .Object <-
          callNextMethod(.Object, ...) #  It then results in a call to the first inherited method after the current method, with the arguments to the current method passed down to the next method
      # check that basins are existing
      if (length(basin) > 0) {
        requete <- new("RequeteDB")
        base <- c(
            getOption("eda.dbname"),
            getOption("eda.host"),
            getOption("eda.port"),
            getOption("eda.user"),
            getOption("eda.password"))
        requete@sql <-
            paste0("select distinct on (basin) basin from dbeel_rivers.rna")
        requete <- stacomirtools::query(requete, base)
        the_basins <- requete@query
        if (!all(basin %in% the_basins$basin))
          stop(paste(
                  "basin not found=",
                  basin[!basin %in% the_basins$basin],
                  " possible values ",
                  paste(the_basins, collapse = ",")
              ))
      }
      # check that emu are existing
      if (length(emu) > 0) {
        if(!require(stacomirtools)) stop("stacomirtools needed to initialize BaseEdaRios")
        requete <- new("RequeteDB")
        base <- c(
            getOption("eda.dbname"),
            getOption("eda.host"),
            getOption("eda.port"),
            getOption("eda.user"),
            getOption("eda.password"))
        requete@sql <-
            paste0("select distinct on (emu) emu from dbeel_rivers.rna")
        requete <- stacomirtools::query(requete, base)
        the_emus <- requete@query
        if (!all(emu %in% the_emus$emu))
          stop(paste(
                  "emu not found=",
                  emu[!emu %in% the_emus$emu],
                  " possible values ",
                  paste(the_emus, collapse = ",")
              ))
      }
      
      
      schema <- .Object@schema
      #      rep1 <- schema%in%c("spain","portugal","france","dbeel","dbeel_rivers")
      #	  tx1 <- "You should be using spain or france or portugal, dbeel or dbeel_rivers schema"
      #      if (!rep1) stop(tx1)
      if (length(zonegeo) > 0) {
        if (!all(zonegeo %in% c("all", "Spain", "France", "Portugal", "Sweden")))
          stop(
              "zonegeo should be one of 'all','Spain','France','Portugal', 'Sweden', 'Finland', 'Norway' "
          )
        #if (length(zonegeo)>1) warning ("You are using multiple choices currently developped for emu, not at the national level")
      }
      #      if (length(basin)>0){
      #      if (!(length(basin)==0) & !(length(emu)==0)) stop("Choose either basin or emu, both cannot be there")
      #       }
      .Object@zonegeo <- zonegeo
      .Object@emu <- emu
      .Object@basin <- basin
      .Object@prkey <- prkey
      .Object
    })




#' load method for EDARios , this method will load the usefull layer from the database into data slot
#' @note this methods overrules the method of BaseEdaRios.R, it checks the shema to choose what data to lo
#' @return BaseEdaRios
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @examples envir_stacomi = new.env()
#' rios <- new('BaseEdaRios', baseODBC = "baseODBCrios", schema = 'spain', joinschema='spain', jointable="rna", table = 'rn', prkey = 'gid', zonegeo = 'Spain')
#' rios <- new('BaseEdaRios', baseODBC = "baseODBCrios", schema = 'portugal', joinschema='portugal', jointable="rna", table = 'rn', prkey = 'gid', zonegeo = 'Portugal')
#' object <- rios
#' rios <- loaddb(rios)
#' for test write 	assign("showmerequest",1,envir=envir_stacomi)

setMethod(
    "loaddb",
    signature = signature("BaseEdaRios"),
    definition = function(object,
        base = c(
            getOption("eda.dbname"),
            getOption("eda.host"),
            getOption("eda.port"),
            getOption("eda.user"),
            getOption("eda.password")
        )) {
      # the connection below is needed to work with glue_sql
      if(!require(stacomirtools)) stop("stacomirtools needed to initialize BaseEdaRios")
      cat(paste("Method loaddb BaseEdaRios \n"))
      con <- DBI::dbConnect(
          drv = RPostgres::Postgres(),
          host = getOption("eda.host"),
          dbname = getOption("eda.dbname"),
          user = getOption("eda.user"),
          port = getOption("eda.port"),
          password = getOption("eda.password")
      )
      # query for river data
      requete <- new("RequeteDBwhere")
      requete@order_by = paste0("ORDER BY rn.", object@prkey)
      requete@select =  paste(
          "SELECT
              rn.gid,
              rn.idsegment,
              rn.source,
              rn.target,
              rn.lengthm,
              rn.nextdownidsegment,
              rn.path,
              rn.issea,
              rn.seaidsegment,
              rn.isfrontier,
              rn.issource,
              rn.isendoreic,
              rn.isinternational,
              rna.emu,
              rna.basin,
              rna.cumnbdam,
              rna.cumheightdam,
              rna.distanceseam ,
              rna.medianflowm3ps,
              rna.dis_m3_pyr_riveratlas,
              rna.slope,
              rna.surfacebvm2,
              rna.surfaceunitbvm2,
              rna.altitudem,
              rna.distancesourcem,
              gerem_zone_4,
              CASE WHEN gerem_zone_4=1 THEN 'ATL_F'
              WHEN gerem_zone_4=2 THEN 'MED'
              WHEN gerem_zone_4=3 THEN 'CANT'
              WHEN gerem_zone_4=4 THEN 'ATL_IB'
              WHEN gerem_zone_4 IS NULL THEN 'CHAN' END
              AS area_sudo
              FROM dbeel_rivers.rn JOIN dbeel_rivers.rna
              on rna.idsegment =  rn.idsegment
              LEFT JOIN eda_gerem.assoc_dbeel_rivers aa
              ON rn.seaidsegment = aa.seaidsegment",
          sep = ""
      )
      # if there is a zonegeo, currently we can select only data in France, Spain and Portugal
      if (any(object@zonegeo != 'all')) {
        level_key <-
            c(
                "France" = "FR",
                "Spain" = "SP",
                "Portugal" = "PT",
                "Sweden" = "SW"
            )
        zone <- dplyr::recode(object@zonegeo,!!!level_key)
        if (object@zonegeo == "Sweden") {
          requete@where <-
              glue::glue_sql("WHERE rn.country in ('SW','FI','NO')", .con = con)
        } else {
          requete@where <-
              glue::glue_sql("WHERE rn.country in ({zone*})", .con = con)
        }
      } else if (object@zonegeo == 'all') {
        requete@where = ""
      } else {
        stop(paste(object@zonegeo, "not supported yet"))
      }
      
      if (!length(object@emu) == 0 & any(object@zonegeo != 'all')) {
        # there is a where query
        emu <- object@emu
        requete@and <-
            glue::glue_sql("AND emu in ({emu*})", .con = con)
      } else if (!length(object@emu) == 0 & object@zonegeo == 'all') {
        # there is no where query so I'm using it first
        emu <- object@emu
        requete@where <-
            glue::glue_sql("WHERE emu in ({emu*})", .con = con)
        
      } else {
        requete@and = ""
      }
      
      if (!length(object@basin) == 0 & (any(object@zonegeo != 'all' | !length(object@emu) ==0))) {
        # there is already a where query coming from zonegeo or emu 
        basin <- object@basin
        # in the following we have either a "" or a "AND emu in (...)" in requete@and
        requete@and <-
            glue::glue_sql(requete@and, " AND basin in ({basin*})", .con = con)
      } else if (!length(object@basin) == 0 &
          object@zonegeo == 'all' &
          length(object@emu) ==0) {
        basin <- object@basin
        requete@where <-
            glue::glue_sql("WHERE basin in ({basin*})", .con = con)
        
      } else {
        # nothing if there is no need for a basin the object@and is either "" or "AND EMU in (...)"
      }
      
      t1 <- Sys.time()
      requete <- stacomirtools::query(requete, base)
      cat(paste("time for query on rn rna @data (mins)", round(difftime(Sys.time(), t1, units = "mins"), 1)), "\n")
      object@data <- requete@query
      cat(paste(
              "riversegment data loaded (@data):",
              nrow(object@data),
              "lines \n"
          ))
      dbDisconnect(con)
      object@data[, "isfrontier"] <-
          as.logical(object@data$isfrontier)
      object@data[, "issource"] <- as.logical(object@data$issource)
      object@data[, "issea"] <- as.logical(object@data$issea)
      object@data[, "isendoreic"] <-
          as.logical(object@data$isendoreic)
      object@data[, "isinternational"] <-
          as.logical(object@data$isinternational)
      return(object)
    }
)






#' load method for EDARios , this method will load additional data from the rna table
#' @param object An object of class BaseEdaRios
#' @param base a connexion string to the database, defaut using options eda.dbname, eda.host, eda.port, eda.user, eda.password
#' @returnType Object of class BaseEdaRios
#' @return BaseEdaRios
#' @author Cedric Briand \email{cedric.briand@@eptb-vilaine.fr}
#' @note
#' to see the queries built by the program run options("stacomiR.printqueries"=1)
setMethod(
    "loaddb_all",
    signature = signature("BaseEdaRios"),
    definition = function(object,
        base = c(
            getOption("eda.dbname"),
            getOption("eda.host"),
            getOption("eda.port"),
            getOption("eda.user"),
            getOption("eda.password")
        )) {
      if(!require(stacomirtools)) stop("stacomirtools needed to initialize BaseEdaRios")
      con <- DBI::dbConnect(
          drv = RPostgres::Postgres(),
          host = getOption("eda.host"),
          dbname = getOption("eda.dbname"),
          user = getOption("eda.user"),
          password = getOption("eda.password")
      )
      # query for river data
      requete <- new("RequeteDBwhere")
      requete@order_by = paste0("ORDER BY rn.", object@prkey)
      requete@select =  "SELECT
          rn.gid,
          rn.source,
          rn.target,
          rn.lengthm,
          rn.nextdownidsegment,
          rn.path,
          rn.issea,
          rn.seaidsegment,
          rn.isfrontier,
          rn.issource,
          rn.isendoreic,
          rn.isinternational,
          rna.*,
          gerem_zone_4,
          CASE WHEN gerem_zone_4=1 THEN 'ATL_F'
          WHEN gerem_zone_4=2 THEN 'MED'
          WHEN gerem_zone_4=3 THEN 'CANT'
          WHEN gerem_zone_4=4 THEN 'ATL_IB'
          WHEN gerem_zone_4=5 THEN 'CHAN'
          WHEN gerem_zone_4=6 THEN 'RhinMeu' END
          AS area_sudo,
          dist_from_gibraltar_km,
          coalesce(cumwettedsurfacem2/10^6,0) as cumwettedsurfacekm2,
          coalesce(cumwettedsurfaceotherm2/10^6,0) AS cumwettedsurfaceotherkm2,
          coalesce(cumwettedsurfacebothm2/10^6,0) AS cumwettedsurfacebothkm2,
          downstreamwettedsurface,
          downstdrainagewettedsurfaceother,
          downstdrainagewettedsurface,
          downstdrainagewettedsurfaceboth,
          drainage_density_perm,
          hydraulicdensityperm2
          FROM dbeel_rivers.rn
          JOIN dbeel_rivers.rna  ON rna.idsegment =  rn.idsegment
          LEFT JOIN eda_gerem.assoc_dbeel_rivers aa ON rn.seaidsegment = aa.seaidsegment
          LEFT JOIN dbeel_rivers.habitat_downstream ON habitat_downstream.idsegment=rn.idsegment
          LEFT JOIN eda_gerem.drainage_downstream ON drainage_downstream.idsegment= rn.idsegment"
      # if there is a zonegeo, currently we can select only data in France, Spain and Portugal
      if (any(object@zonegeo != 'all')) {
        level_key <- c("France" = "FR",
            "Spain" = "SP",
            "Portugal" = "PT")
        zone <- dplyr::recode(object@zonegeo,!!!level_key)
        requete@where <-
            glue::glue_sql("WHERE rn.country in ({zone*})", .con = con)
      } else if (object@zonegeo == 'all') {
        requete@where = ""
      } else {
        stop(paste(object@zonegeo, "not supported yet"))
      }
      if (length(object@emu) == 0) {
        requete@and = ""
      } else if (!length(object@emu) == 0 &
          any(object@zonegeo != 'all')) {
        emu <- object@emu
        requete@and <-
            glue::glue_sql("AND emu in ({emu*})", .con = con)
      } else if (!length(object@emu) == 0 & object@zonegeo == 'all') {
        emu <- object@emu
        requete@and <-
            glue::glue_sql("WHERE emu in ({emu*})", .con = con)
      }
      
      
      if (length(object@basin) == 0) {
        requete@and <- requete@and # nothing to add
      } else if (!length(object@basin) == 0 &
          (any(object@zonegeo != 'all') | !length(object@emu) == 0)) {
        # there is a where clause
        basin <- object@basin
        requete@and <- paste0(requete@and,
            glue::glue_sql("AND basin in ({basin*})", .con = con))
      } else if (!length(object@basin) == 0 &
          (object@zonegeo == 'all' & !length(object@emu) == 0)) {
        # this is a where clause (not and)
        basin <- object@basin
        requete@and2 <-
            glue::glue_sql("WHERE basin in ({basin*})", .con = con)
      }
      cat()
      t1 <- Sys.time()
      requete <- stacomirtools::query(requete, base)
      cat(paste(requete@sql, "\n"))
      cat(paste("time for query (mins)", round(
                  difftime(Sys.time(), t1, units = "mins"), 1
              )))
      object@data <- requete@query
      object@data[, "isfrontier"] <-
          as.logical(object@data$isfrontier)
      object@data[, "issource"] <- as.logical(object@data$issource)
      object@data[, "issea"] <- as.logical(object@data$issea)
      object@data[, "isendoreic"] <-
          as.logical(object@data$isendoreic)
      object@data[, "isinternational"] <-
          as.logical(object@data$isinternational)
      return(object)
    }
)


#' load method for EDARios, this method will load additional data from the rna table
#' @returnType Object of class BaseEdaRios
#' @return BaseEdaRios
#' @author Maria Mateo \email{mmateo@@azti.es}
#' @note
#' for test write assign("showmerequest",1,envir=.GlobalEnv)
setMethod(
    "loaddb_width",
    signature = signature("BaseEdaRios"),
    definition = function(object,
        base = c(
            getOption("eda.dbname"),
            getOption("eda.host"),
            getOption("eda.port"),
            etOption("eda.user"),
            getOption("eda.password")
        )) {
      con <- DBI::dbConnect(
          drv = RPostgres::Postgres(),
          host = getOption("eda.host"),
          dbname = getOption("eda.dbname"),
          user = getOption("eda.user"),
          port = getOpton("eda.port"),
          password = getOption("eda.password")
      )
      # query for river data
      requete <- new("RequeteDBwhere")
      
      
      requete@select =  paste(
          "with electro_surface as (
              select
              dbeel_station.op_id,
              dbeel_station.op_placename,
              dbeel_station.op_gis_layername,
              dbeel_station.the_geom,
              dbeel_station.geom_reproj,
              dbeel_station.x,
              dbeel_station.y,
              dbeel_electrofishing.ob_id,
              dbeel_electrofishing.ob_starting_date,
              dbeel_electrofishing.ob_op_id,
              dbeel_electrofishing.ef_wetted_area,
              dbeel_electrofishing.ef_fished_length,
              dbeel_electrofishing.ef_fished_width
              FROM sudoang.dbeel_station
              JOIN sudoang.dbeel_electrofishing ON dbeel_station.op_id = dbeel_electrofishing.ob_op_id
              where dbeel_electrofishing.ef_fished_width !=10 and dbeel_electrofishing.ef_fished_width !=20
              and dbeel_electrofishing.ef_fished_width !=30 and dbeel_electrofishing.ef_fished_width !=40
              and dbeel_electrofishing.ef_fished_width !=50
              ),
              joining_all as(
              select
              electro_surface.*,
              rn.gid,
              rn.idsegment,
              rn.geom,
              rn.country,
              rna.distanceseam,
              rna.surfacebvm2,
              rna.name,
              rna.basin,
              rna.riverwidthm,
              rna.shreeve,
              rna.emu,
              st_distance(electro_surface.geom_reproj,rn.geom) as distance
              from electro_surface
              join dbeel_rivers.rn on st_dwithin(electro_surface.geom_reproj,rn.geom,0.1)
              join dbeel_rivers.rna on rn.idsegment = rna.idsegment order by distance asc, surfacebvm2 desc
              ) select distinct on (ob_id) * from joining_all",
          sep = ""
      )
      # if there is a zonegeo, currently we can select only data in France, Spain and Portugal
      if (any(object@zonegeo != 'all')) {
        level_key <- c("France" = "FR",
            "Spain" = "SP",
            "Portugal" = "PT")
        zone <- dplyr::recode(object@zonegeo,!!!level_key)
        requete@where <-
            glue::glue_sql("WHERE country in ({zone*})", .con = con)
        
      } else if (object@zonegeo == 'all') {
        requete@where = ""
      } else {
        stop(paste(object@zonegeo, "not supported yet"))
      }
      if (!is.null(object@emu) & any(object@zonegeo != 'all')) {
        emu <- object@emu
        requete@and <-
            glue::glue_sql("AND emu in ({emu*})", .con = con)
      } else if (!is.null(object@emu) & object@zonegeo == 'all') {
        emu <- object@emu
        requete@and <-
            glue::glue_sql("WHERE emu in ({emu*})", .con = con)
        
      } else {
        requete@and = ""
      }
      
      t1 <- Sys.time()
      requete <- stacomirtools::query(requete, base)
      cat(paste("time for query (mins)", round(
                  difftime(Sys.time(), t1, units = "mins"), 1
              )))
      object@data <- requete@query
      return(object)
    }
)


#' load method for shapefiles
setMethod(
    "loadshp",
    signature = signature("BaseEdaRios"),
    definition = function(object, geom = "geom") {
      if(!require(stacomirtools)) stop("stacomirtools needed to initialize BaseEdaRios")
      # object<-baselec
      # open connexion for glue_sql
      force(geom)
      con <- DBI::dbConnect(
          drv = RPostgres::Postgres(),
          host = getOption("eda.host"),
          dbname = getOption("eda.dbname"),
          user = getOption("eda.user"),
          password = getOption("eda.password")
      )
      
      # name of the layer according to zonegeo
      schema <- object@schema
      table  <- object@table
      key <- object@prkey
      geom <- geom
      basin <- object@basin
      emu <- object@emu
      zone <-
          switch(
              object@zonegeo,
              France = 'FR',
              Spain = 'SP',
              Portugal = 'PT',
              all = 'all'
          )
      
      # query the where clause serves nothing but this way I have two and clauses
      
      if (zone != 'all'){
        where <- glue::glue_sql(.con=con, "WHERE country= {zone}")
      }  else {
        where <- "WHERE TRUE"
      }
      
      if (length(emu)>0){
        and1 <- glue::glue_sql(.con=con, "  AND emu in ({emu*}) ")
      }  else {
        and1 <- ""
      }
      
      if (length(basin)>0){
        and2 <- glue::glue_sql(.con=con, "  AND basin in ({basin*}) ")
      }  else {
        and2 <- ""
      }
      
      select <-
          glue::glue_sql("select r.{`key`}, {`geom`} AS geom FROM {`schema`}.{`table`} r
                  ", where, and1, and2,
              .con = con)  
      
      
      object@shp <-  st_read(dsn= con,
          query = select)
      
      dbDisconnect(con)
      return(object)
      
    }
)

#' import_column adds the value of column in the dataframe, these columns have to exist there
#' this function will write the data in the appropriate schema : spain, portugal or france using slot schema
#' @return nothing
#' @param columns (character) character name of the columns to update
#' @author cedric
#' @export
# columns=c("cs_height", "cs_nbdams")
# columnsbase = c("cumnbdam","cumheightdam")
setMethod(
    "import_column",
    signature = signature("BaseEdaRios"),
    definition = function(object,
        columns,
        columnsbase,
        ask = TRUE,
        base = c(
            getOption("eda.dbname"),
            getOption("eda.host"),
            getOption("eda.port"),
            getOption("eda.user"),
            getOption("eda.password")
        ),
        ...) {
      #browser()
      if (any(class(columns) != "character"))
        stop ("columns must be a character")
      if (any(class(columnsbase) != "character"))
        stop ("columnsbase must be a character")
      if (!all(columns %in% names(object@data)))
        stop(paste("column(s)", columns[!columns %in% names(object@data)], "are not in the object@data"))
      if (nrow(object@data) == 0)
        stop ("No data in rios, did you run the calculations ?")
      if (length(columns) != length(columnsbase))
        stop("Different length of columns and columnbase vectors")
      ###########################
      # initialize
      ###########################
      con <- DBI::dbConnect(
          drv = RPostgres::Postgres(),
          host = getOption("eda.host"),
          dbname = getOption("eda.dbname"),
          user = getOption("eda.user"),
          password = getOption("eda.password")
      )
      
      
      
      ###########################
      # confirmDialog function
      ###########################
      
      confirmDialog <-
          function(message,
              handlerok = NULL,
              handlercancel = NULL) {
        window <- gwindow("Confirmation", height = 7)
        group <- ggroup(container = window)
        gimage("info",
            dirname = "stock",
            size = "dialog",
            container = group)
        ## A group for the message and buttons
        inner.group <- ggroup(horizontal = FALSE, container = group)
        glabel(message, container = inner.group, expand = TRUE)
        ## A group to organize the buttons
        button.group <- ggroup(container = inner.group)
        ## Push buttons to right
        addSpring(button.group)
        gbutton("ok", handler = handlerok, container = button.group)
        gbutton("cancel", handler = handlercancel, container = button.group)
        return()
      }
      
      ###########################
      # test_column function
      ###########################
      testcolumn = function() {
        requete <- new("RequeteDB")
        requete@sql <-
            paste0("SELECT * FROM ", object@schema, ".rna", " limit 1")
        requete <- stacomirtools::query(requete, base)
        data <- requete@query
        if (!all(columnsbase %in% colnames(data)))
          cat("column", columnsbase[!columnsbase %in% colnames(data)], " is missing \n")
        return(all(columnsbase %in% colnames(data)))
      }
      
      ###########################
      # fill_column function
      ###########################
      
      fill_column = function() {
        # initial checks
        con <- poolCheckout(pool)
        data <- object@data
        key <- object@prkey
        data <- data[, c(key, columns)]
        
        
        cat("ecriture dans la base\n")
        t1 <- Sys.time()
        UPDATE <-
            glue::glue_sql("UPDATE ", object@schema, ".rna", .con = con)
        WHERE <-
            glue::glue_sql(" WHERE ", key, " = rna.{`key`}", .con = con)
        
        progres <- winProgressBar(
            title = "database insertion",
            label = paste("progression",
                min = 0,
                max = 1),
            initial = 0,
            width = 400
        )
        error = list()
        lapply(seq_len(nrow(data)), function(i) {
              setWinProgressBar(progres,
                  i / nrow(data),
                  label =
                      sprintf("insertion %s, row %i, %i %%", "rios", i, round(100 *
                                  i / nrow(data))))
              #
              id = data[i, key]
              value = data[i, columns]
              value[is.na(value)] <- 'NULL'
              # glue sql will use arguments tbl, col, value and id
              query <- glue::glue_sql(UPDATE,
                  " SET ({`columnsbase`*})=({value*})",
                  " WHERE ",
                  key,
                  " = {id}",
                  .con = con)
              tryCatch({
                    dbExecute(con, sqlInterpolate(ANSI(), query))
                  }, error = function(e) {
                    error[i] <<- e
                  })
            })
        
        
        poolReturn(con)
        print(Sys.time() - t1)
        close(progres)
        return(error)
      }
      ###################################
      # main part of the function below
      ##################################
      res <- testcolumn()
      # if true all columns in
      if (res) {
        if (ask) {
          confirmDialog(
              paste(
                  "Columns",
                  paste(columns, collapse = ","),
                  "will replace",
                  paste(columnsbase, collapse = ","),
                  "for id of table, confirm ?"
              ),
              handlerok <- function(h, ...) {
                error <-
                    fill_column() # called as it has been chosen to "replace the table"
                cat(unlist(lapply(error, function(X)
                              X[X != 1])))
                poolClose(pool)
                dispose(h$obj)
              },
              handlercancel <- function(h, ...) {
                dispose(h$obj)
                poolClose(pool)
              }
          )
        }	else {
          # the user don't want to ask before filling in the column
          error <- fill_column()
          cat(unlist(lapply(error, function(X)
                        X[X != 1])))
          poolClose(pool)
          dispose(h$obj)
        }
      } else {
        cat("You have to create the column first")
      }
      return(invisible(NULL))
    }
)
