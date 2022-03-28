# .r  class for dams in SUDOANG
#
# EDA2.3 
# Cédric Briand Maria Matteo
###############################################################################

#' @title BaseEdaDams class 
#' @note daughter class for working with dams in dbeel
#' @author Celine Jouanin, Cédric Briand
#' @slot data="data.frame" inherited from BaseEda
#' @slot baseODBC="character" inherited from BaseEda
#' @slot table the name of the table to load inherited from BaseEda
#' @slot prkey the primary key of the table to load inherited from BaseEda
#' @slot schema="character" the schema name of the table inherited from BaseEda
#' @slot zonegeo="character" the area of the ccm selected for the analysis (should contain all sea outlets (wso_id corresponding to the area) 



#' @example object=new("BaseEdaDams")
setClass(Class="BaseEdaDams",representation=representation(zonegeo="character",
        translate_names="data.frame",
        jointable="character",
        joinschema="character"), 
	contains="BaseEda")

#' @example object=new("BaseEdaDams", baseODBC=c("eda2.3","postgres",passwordlocal), zonegeo="Spain")
#'  
setMethod("initialize", "BaseEdaDams",
    function(.Object, schema=NULL, zonegeo = "France", ...) {
      #browser()
      .Object <- callNextMethod(.Object, ...)
      if (is.null(zonegeo)) {
        # OK do nothing
      } else if (!zonegeo %in% c("France", "Spain", "Portugal")) {
        cat("choosing no national level")
      } else {
        cat(paste("zonegeo set as ",zonegeo))
      }
      .Object@zonegeo <- zonegeo
      .Object
    })




#' load method for sudoang , this method will load the usefull layer from the database into data slot
#' @return BaseEdaDams
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @examples envir_stacomi = new.env()
#' for test write 	assign("showmerequest",1,envir=envir_stacomi)
#TODO develop basins 
setMethod("loaddb",signature=signature("BaseEdaDams"),definition=function(object) {
      # loading names disctionary
      # the connection below is needed to work with glue_sql
      con <- DBI::dbConnect(drv = dbDriver("PostgreSQL"),
          host = options("sqldf.RPostgreSQL.host")[[1]],
          dbname= options("sqldf.RPostgreSQL.dbname")[[1]],
          user= options("sqldf.RPostgreSQL.user")[[1]],
          password= passwordlocal)
      
      
      ############################
      # dictionnary
      ############################
      
      
      requete<-new("RequeteODBC")
	  requete@baseODBC<-get(object@baseODBC,envir=.GlobalEnv)
      requete@sql=  "SELECT *  FROM sudoang.translate_names"            
      requete<-connect(requete) 
      object@translate_names <-   requete@query
      
      ##########################
      # Main table
      #########################
      requete<-new("RequeteODBCwhere")
      requete@baseODBC<-get(object@baseODBC,envir=.GlobalEnv)
      countrycode<- switch(object@zonegeo,France='FR',Spain='SP', Portugal='PT')
      countryschema<- tolower(object@zonegeo)
      joinschema <- object@joinschema # this is redundant with contryschema perhaps simplify later...
      jointable <- object@jointable
          requete@select<- paste0("SELECT  st_x(st_transform(the_geom, 3035)) as x, 
		  st_y(st_transform(the_geom, 3035)) as y, 
		  st_srid(st_transform(the_geom, 3035)) as srid, 
		  o.*,
          p.*,
		  'http://maps.google.fr/maps?q='||st_y(st_transform(o.the_geom,4326))||','||st_x(st_transform(o.the_geom,4326)) AS googlemapscoods,
          d.idsegment,
          rna.basin,
		  rna.emu,
		  rna.altitudem,
          rna.distanceseam
           from sudoang.dbeel_obstruction_place o JOIN
		  sudoang.dbeel_physical_obstruction p on  o.op_id=p.ob_op_id ",
          "LEFT JOIN ",joinschema,".",jointable," d ON d.op_id=o.op_id ",
          "LEFT JOIN ",joinschema,".rna on d.idsegment=rna.idsegment")
     
      # per country
      if (object@zonegeo%in%c("Spain","France","Portugal")){
        zone<- switch(object@zonegeo,France="FR",Spain="SP", Portugal="PT")
        requete@where <- glue::glue_sql("WHERE country= {zone}",.con=con)
        #requete<-connect(requete) 
      }
      # All
      else if (object@zonegeo=="all"){
        requete@where=""	
      # per EMU
      } else {
	    emu<- object@zonegeo
        requete@where <- glue::glue_sql("WHERE emu= {emu}",.con=con)
	  }
	  t1<-Sys.time()
	  requete<-connect(requete) 
	  cat(paste("time for query (mins)",round(difftime(Sys.time(),t1,units="mins"),2),"\n"))
	  object@data<-requete@query      
      RPostgreSQL::dbDisconnect(con)
      cat(paste(nrow(object@data), "row loaded for dam in", object@zonegeo))
	  return(object)
      
	})
# generic is created in init
# object <-DamsAll
setMethod("save_to_maria",
		signature=signature("BaseEdaDams"),
		definition=function(object, file = stop("'file' must be specified")) {
			dams <- object@data
			ma <- match(colnames(dams),c(object@translate_names$dbeelcol))
			dams <- dams[,!is.na(ma)]
			ma <- match(colnames(dams),object@translate_names$dbeelcol)
			colnames(dams) <- object@translate_names$dbeelcol[ma]
			save(dams,
          file = file,                  
          envir =environment())
    })
