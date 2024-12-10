# BaseEdaCCMriversegmentsdbeel.r  class for EDA
# done to load data directly from the dbeel
#
# EDA2.0
# ONEMA, IAV, IRSTEA
# Author: Cédric Briand
###############################################################################

#' @title BaseEdaCCMriversegmentsdbeel class
#' this class has slots similar to BaseEdaCCMriversegmentsdbeel but contains
#' @note daughter class of BaseEdaCCMRiversegments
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
#' @example object=new("BaseEdaCCMriversegmentsdbeel")
setClass(
    Class = "BaseEdaCCMriversegmentsdbeel",
    representation = representation(
        zonegeo = "character",
        datadbeel = "data.frame",
        datajoindbeel = "data.frame",
        sourcedatadbeel = "data.frame",
        namesourcedatadbeel = "character",
        namestid = "character",
        dataprovider = "character",
        viewoperation = "character"
    ),
    prototype = prototype(),
    contains = "BaseEdaCCMriversegments"
)

# setValidity("BaseEdaCCMriversegmentsdbeel",function(object)
# 		{
# 			rep1=object@joinschema=="oria"|object@joinschema=="wrbd"|object@joinschema=="anglian"|object@joinschema=="wrbd"
# 			tx1="the joinschema should only be oria or wrbd or anglian"
# 			rep2=object@jointable=="oria_ccm_500"|object@jointable=="wrbd_station_ccm_500"|object@jointable=="anglian_station_ccm_500"
# 			tx2="the jointable should only be oria_ccm_500 or wrbd_station_ccm_500 or anglian_station_ccm_500"
# 			rep3=object@viewoperation=="dbeel.view_electrofishing"
# 			tx3="the view loaded should only be dbeel.view_electrofishing"
# 			rep4=is.null(object@dataprovider)|
# 					object@dataprovider=="Laurent Beaulaton"|
# 					object@dataprovider=="Russell Poole & Elvira de Eito"|
# 					object@dataprovider=="Esti Diaz"|
# 					object@dataprovider=="Miran Apprahamian"
# 			tx4="dataprovider limited to : NULL (all selected), Laurent Beaulaton Russell | Poole & Elvira de Eito | Esti Diaz | Miran Apprahamian"
# 			return(ifelse(rep1 & rep2 & rep3 & rep4 , TRUE ,c(tx1,tx2,tx3,tx4)[!c(rep1,rep2,rep3,rep4)]))
# 		})

#' load method for BaseEdaCCMriversegmentsbd_map , this method will load the usefull layer from the database into data slot
#' but only for the geographical area selected (france) as the ccm is too big
#' will also load table of joined data
#' @note in practise we join ccm<gid>jointable<st_id>sourcedatadbeel<op_id>view_electrofishing
#' @returnType Object of class BaseEdaCCMriversegmentsdbeel
#' @return BaseEdaCCMriversegmentsdbeel
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object <- dbeel
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("loaddb", signature = signature("BaseEdaCCMriversegmentsdbeel"), definition = function(object) {
    # 1/ loading the view electrofishing
    requete <- new("RequeteODBCwhere")
    requete@baseODBC <- get(object@baseODBC)
    # below how to use sql from a source file
    # con  <-  file(paste(pgwd,"/EDAcommun/sql/implementation_pose/selectelectrofishing.sql",sep=""))
    # requete@select <- readLines(con) # need a line with nothing at the end of the text
    # close(con)
    requete@select <- paste("select * from ", object@viewoperation, sep = "")
    if (length(object@dataprovider) != 0) {
        requete@where <- paste("where ob_dp_name= '", object@dataprovider, "'", sep = "")
    }
    requete <- connect(requete)
    object@datadbeel <- requete@query
    cat(paste("data from the dbeel database loaded:", nrow(object@datadbeel), "lines\n"))
    # 2/ loading the table sourcedatadbeel, the daughter table in the dbeel which contains station name
    requete <- new("RequeteODBCwhere")
    requete@baseODBC <- get(object@baseODBC) # here connection to the dbeel
    requete@select <- paste("select ", object@namestid, " as st_id from ", object@namesourcedatadbeel, sep = "") # j'ai retir� locationcode
    requete <- connect(requete)
    object@sourcedatadbeel <- requete@query
    cat(paste("data from the dbeel database daughter table loaded:", nrow(object@sourcedatadbeel), "lines\n"))
    # 3/loading the data from the riversegments
    # requete@select <- paste("select ", object@namestid, " as st_id, locationcode from ",object@namesourcedatadbeel,sep="")
    # 			requete <- connect(requete)
    # 			object@sourcedatadbeel <- requete@query
    # 			cat(paste("data from the dbeel database daughter table loaded:",nrow(object@sourcedatadbeel),"lines\n"))
    # 			# 3/loading the data from the riversegments
    # 			requete <- new("RequeteODBCwhere")
    # 			requete@baseODBC <- get(object@baseODBC)
    # 			requete@order_by=paste("ORDER BY",object@prkey)
    # 			requete@select=  paste("SELECT * FROM ", object@schema,".",object@table,sep="")
    # 			requete@where =paste("where wso_id in (select wso_id from europe.wso where area='",object@zonegeo,"')",sep="")
    # 			requete <- connect(requete)
    # 			object@data <- requete@query
    cat(paste("no loading of the riversegment for this class, insert them manually:", nrow(object@data), "lines\n"))
    # 4/ joining data from the jointable
    requete <- new("RequeteODBCwhere")
    requete@baseODBC <- get("baseODBCccm")
    requete@select <- paste("select id,op_id,gid,wso1_id,distance from ", object@joinschema, ".", object@jointable, sep = "") # j'ai remplac� st_id par op_id
    requete <- connect(requete)
    object@datajoindbeel <- requete@query
    cat(paste("data from the joinschema.jointable loaded:", nrow(object@datajoindbeel), "lines\n"))
    return(object)
})

#' This method will calculate densities using the FSA package
#' @returnType Object of class BaseEdaCCMriversegmentsdbeel
#' @return BaseEdaCCMriversegmentsdbeel
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object <- dbeel
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("calculatedensities", signature = signature("BaseEdaCCMriversegmentsdbeel"), definition = function(object) {
    ele <- object@datadbeel
    if (!"FSA" %in% installed.packages()) source("EDACCM/FSA_install_help.R")
    require(FSA)
    ele$NCS <- NA
    ele$LCI <- NA
    ele$UCI <- NA
    ele$p <- NA
    ele$densCS <- NA
    ele$nbp2[ele$ef_nbpas == 1] <- NA
    ele$nbp3[ele$ef_nbpas == 1] <- NA
    ele$nbp3[ele$ef_nbpas == 2] <- NA
    ele[rowSums(ele[, c("nbp1", "nbp2", "nbp3")], na.rm = TRUE) == 0, "NCS"] <- 0
    ele[rowSums(ele[, c("nbp1", "nbp2", "nbp3")], na.rm = TRUE) == 0, "densCS"] <- 0
    index <- is.na(ele$NCS) & !is.na(ele$nbp2) # si pas de deuxi�me passage pas la peine calculer et restera NA
    ele_calc <- subset(ele, index) # 4077
    ele_noncalc <- subset(ele, !index) # 26284-4077
    progres <- winProgressBar(
        title = "progression",
        label = "progression %",
        min = 1,
        max = nrow(ele_calc),
        initial = 1,
        width = 400
    )
    for (i in 1:nrow(ele_calc)) {
        info <- sprintf("%f calcule", round(100 * i / nrow(ele_calc)))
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
    ele <- rbind(ele_calc, ele_noncalc)
    # edit(ele)
    test <- ele$totalnumber < rowSums(ele[, c("nbp1", "nbp2", "nbp3")], na.rm = TRUE)
    test[is.na(test)] <- FALSE
    ele[test, "totalnumber"] <- rowSums(ele[test, c("nbp1", "nbp2", "nbp3")], na.rm = TRUE)
    test <- ele$ob_dp_name == "Laurent Beaulaton" & ele$ef_nbpas >= 1 & is.na(ele$nbp1)
    test[is.na(test)] <- FALSE
    ele[test, "nbp1"] <- 0
    test <- ele$ob_dp_name == "Laurent Beaulaton" & ele$ef_nbpas >= 2 & is.na(ele$nbp2)
    test[is.na(test)] <- FALSE
    ele[test, "nbp2"] <- 0

    test <- ele$ob_dp_name == "Laurent Beaulaton" & ele$ef_nbpas >= 3 & is.na(ele$nbp3)
    test[is.na(test)] <- FALSE
    ele[test, "nbp3"] <- 0
    test <- ele$ob_dp_name == "Laurent Beaulaton" & rowSums(ele[, c("nbp1", "nbp2", "nbp3")], na.rm = TRUE) == 0 & is.na(ele$totalnumber)
    ele[test, "totalnumber"] <- 0
    object@datadbeel <- ele
    return(object)
})
