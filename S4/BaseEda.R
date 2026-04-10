# BaseEda.r mother class for EDA
#
# EDA2.0
# ONEMA, IAV, IRSTEA
# Author: Cedric Briand
###############################################################################




#' @title BaseEda class
#' @note MotherClass for eda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' @slot data="data.frame"
#' @slot baseODBC="character"
#' @slot schema="character" the schema name of the table
#' @slot table the name of the table to load
#' @slot prkey the primary key of the table to load
#' @example object=new("BaseEda")
setClass(
    Class = "BaseEda", representation = representation(data = "data.frame", baseODBC = "character", schema = "character", table = "character", prkey = "character"),
    prototype = prototype(data = data.frame(), baseODBC = "baseODBC", schema = "dbeel", table = "", prkey = "")
)
#' this method should either return TRUE or a textual object
#' for debug object <-ccm

#' @example new("BaseEda",baseODBC=c("eda2local"))
#' new("BaseEda")
#' new("BaseEda",baseODBC=c("eda2local"))
setMethod(
    "initialize", "BaseEda",
    function(.Object, baseODBC = c("baseODBCccm"), schema = "dbeel", table = "", prkey = "", data = data.frame(), ...) {
        .Object <- callNextMethod(.Object, ...)
        if (length(baseODBC) != 1) stop("baseODBC must have length 1")
        .Object@baseODBC <- baseODBC
        .Object@schema <- schema
        .Object@table <- table
        .Object@prkey <- prkey
        .Object@data <- data
        .Object
    }
)



setValidity("BaseEda", function(object) {
    rep1 <- length((object@baseODBC)) == 1
    tx1 <- "the length of the ODBC string contained in the slot must be 1"
    rep4 <- length(object@schema) == 1
    tx4 <- "the length of the slot @schema must be one"
    rep5 <- length(object@table) == 1
    tx5 <- "the length of the slot @table must be one"
    rep6 <- length(object@prkey) == 1
    tx6 <- "the length of the slot @prkey must be one"
    requete <- new("RequeteODBCwhere")
    rep7 <- TRUE
    # requete@baseODBC<-get(object@baseODBC)
    # requete@select=  paste("SELECT count(*) FROM ", object@schema,".",object@table,sep="")
    # requete<-connect(requete)
    return(ifelse(rep1 &
        rep4 & rep5 & rep6,
    TRUE,
    c(
        tx1,
        tx4, tx5, tx6
    )[!c(rep1, rep4, rep5, rep6)]
    ))
})


#' load method for EDA, this method will load the usefull layer from the database into data
#' @note  querying the CCM database see \url{http://62.160.92.241:8066/trac/wiki/Cookbook%20ODBC for help}
#' @returnType Object of class BaseEda
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
#' for debug object<-ccm
#' for test write 	assign("showmerequest",1,envir=.GlobalEnv)
setMethod("loaddb", signature = signature("BaseEda"), definition = function(object) {
    requete <- new("RequeteODBCwhere")
    requete@baseODBC <- get(object@baseODBC)
    requete@order_by <- paste("ORDER BY", object@prkey)
    requete@select <- paste("SELECT * FROM ", object@schema, ".", object@table, sep = "")
    requete <- connect(requete)
    object@data <- requete@query
    return(object)
})
#' viewvector method creates a postgresSQL view which is a selection from a vector
#' @note  if the vector is very large (i.e. a whole ccm layer) the query takes some times
#' pb le print ne s'affiche pas en dehors de la fonction
#' @returnType Object of class BaseEda
#' @return BaseEda
#' @author Cedric Briand \email{cedric.briand@@lavilaine.com}
setMethod("viewvector", signature = signature("BaseEda"), definition = function(object, vecteurid, viewname = "v1") {
    # verifying that the vector corresponds to the key
    if (!all(vecteurid %in% object@data[, object@prkey])) stop("at least one element is not in the key")
    requete <- new("RequeteODBC")
    requete@baseODBC <- get(object@baseODBC)
    requete@sql <- paste(
        "DROP VIEW IF EXISTS ", viewname, ";",
        " CREATE OR REPLACE VIEW ", object@schema, ".", viewname, " as SELECT * FROM ", object@schema, ".", object@table, " WHERE ",
        object@prkey, " in ", vector_to_listsql(vecteurid), ";"
    )
    requete@silent <- FALSE
    requete <- connect(requete)
    return("OK")
})

#' pretty_table accesses a table defined by a query and reports it using kable
#' @returnType a kable table
#' @return kable
#' @author Cedric Briand \email{cedric.briand@@eptb-vilaine.fr}
#' # sql="SELECT * FROM dbeel_nomenclature.obstruction_type;"
#' # object <- rios
setMethod("pretty_table", signature = signature("BaseEda"), definition = function(object, sql) {
    # verifying that the vector corresponds to the key
    requete <- new("RequeteDB")
    requete@dbname <- getOption("eda.dbname")
    requete@host <- getOption("eda.host")
    requete@port <- as.character(getOption("eda.port"))
    requete@user <- getOption("eda.user")
    requete@password <- getOption("eda.password")
    requete@sql <- sql
    requete <- stacomirtools::query(requete)
    return(kable(getquery(requete)))
})

#' import_colums add a vector using update in several columns of the database
#' @return nothing
#' @note this function will not be used to drop / create column, see importcolumn for that
#' @param columns (character vector) the name of the  columns
#' @author cedric
#' pour debug main_CCM_spain.R ROE object<-roeccm
#' @export
setMethod("import_columns", signature = signature("BaseEda"), definition = function(object, columns, display = FALSE, ...) {
    # gwidget method to display the message
    confirmDialog <- function(message, handlerok = NULL, handlercancel = NULL) {
        window <- gwindow("Confirmation", height = 7)
        group <- ggroup(container = window)
        gimage("info", dirname = "stock", size = "dialog", container = group)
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
    fill_column <- function() {
        cat("ecriture dans la base\n")
        progres <- winProgressBar(
            title = "progression",
            label = "progression %",
            min = 1,
            max = nrow(object@data),
            initial = 1,
            width = 400
        )
        if (display) assign("showmerequest", 1, envir = .GlobalEnv)
        requete <- new("RequeteODBC")
        requete@baseODBC <- get(object@baseODBC)
        requete@open <- TRUE
        t1 <- Sys.time()
        object@data[, columns][is.na(object@data[, columns])] <- ""
        # this will affect content but not outside the function
        for (i in 1:nrow(object@data)) {
            info <- sprintf("%d%% ecrit", round(100 * i / nrow(object@data)))
            setWinProgressBar(progres, value = i, label = info)
            requete@sql <- paste("UPDATE ", object@schema, ".", object@table,
                " SET (", paste(columns, sep = "", collapse = ","),
                ")=(", paste(object@data[i, columns], sep = "", collapse = ","),
                ") WHERE ",
                object@prkey, " = ",
                object@data[i, object@prkey],
                ";",
                sep = ""
            )
            requete <- connect(requete)
        } # end for
        print(Sys.time() - t1)
        odbcCloseAll()
        if (display) remove("showmerequest", envir = .GlobalEnv)
        close(progres)
    }
    # main part of the function below
    if (!all(columns %in% names(object@data))) stop(paste("all", columns, "are not in the object@data, you should create them prior to launching this wonderfull function"))
    requete <- new("RequeteODBC")
    requete@baseODBC <- get(object@baseODBC)
    requete@sql <- paste("SELECT * FROM ", object@schema, ".", object@table, " limit 1", sep = "")
    requete <- connect(requete)
    if (all(columns %in% names(requete@query))) {
        fill_column()
    } else {
        stop("all column names are not in the table of the database you dump oaf")
    }
})
#' import_colums add a vector using update in several columns of the database
#' @return nothing
#' @note this function will not be used to drop / create column, see importcolumn for that
#' @param columns (character vector) the name of the  columns
#' @author cedric
#' pour debug main_CCM_spain.R ROE object<-roeccm object<-resultmodel columns<-rescolumns
#' @export
setMethod("insert_into", signature = signature("BaseEda"), definition = function(object, columns, display = FALSE, ...) {
    insert_into <- function() {
        cat("ecriture dans la base\n")
        progres <- winProgressBar(
            title = "progression",
            label = "progression %",
            min = 1,
            max = nrow(object@data),
            initial = 1,
            width = 400
        )
        if (display) assign("showmerequest", 1, envir = .GlobalEnv)
        requete <- new("RequeteODBC")
        requete@baseODBC <- get(object@baseODBC)
        requete@open <- TRUE
        t1 <- Sys.time()
        object@data[, columns][is.na(object@data[, columns])] <- ""
        # this will affect content but not outside the function
        for (i in 1:nrow(object@data)) {
            info <- sprintf("%d%% ecrit", round(100 * i / nrow(object@data)))
            setWinProgressBar(progres, value = i, label = info)
            requete@sql <- paste("INSERT INTO ", object@schema, ".", object@table,
                "(", paste(columns, sep = "", collapse = ","),
                ")VALUES (", paste(object@data[i, columns], sep = "", collapse = ","),
                ");",
                sep = ""
            )
            requete <- connect(requete)
        } # end for
        print(Sys.time() - t1)
        if (display) remove("showmerequest", envir = .GlobalEnv)
        odbcCloseAll()
        close(progres)
    }
    # main part of the function below
    if (!all(columns %in% names(object@data))) 
	stop(paste("all columns are not in the object@data, 
	you should create them prior to launching this wonderfull function"))
    requete <- new("RequeteODBC")
    requete@baseODBC <- get(object@baseODBC)
    requete@sql <- paste("SELECT * FROM ", object@schema, ".", object@table, " limit 1", sep = "")
    requete <- connect(requete)
    if (all(columns %in% names(requete@query))) {
        insert_into()
    } else {
        stop("all column names are not in the table of the database you dump oaf")
    }
})
#' import_column adds a new column into the dataframe. It must be passed the name of this newcolumn
#' @return nothing
#' @param newcolumn (character) the name of the new column
#' @param newcolumntype (character) the sql type
#' @author cedric
#' @export
setMethod("import_column", signature = signature("BaseEda"), definition = function(object, newcolumn, newcolumntype = "numeric", display = FALSE, askbeforefill = TRUE, ...) {
    confirmDialog <- function(message, handlerok = NULL, handlercancel = NULL) {
        window <- gwindow("Confirmation", height = 7)
        group <- ggroup(container = window)
        gimage("info", dirname = "stock", size = "dialog", container = group)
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
    create_column <- function() {
        cat("creation de la colonne\n")
        requete <- new("RequeteODBC")
        requete@baseODBC <- get(object@baseODBC)
        requete@sql <- paste("ALTER TABLE ", object@schema, ".", object@table, " ADD COLUMN ", newcolumn, " ", newcolumntype, sep = "")
        requete <- connect(requete)
    }
    fill_column <- function() {
        cat("ecriture dans la base\n")
        progres <- winProgressBar(
            title = "progression",
            label = "progression %",
            min = 1,
            max = nrow(object@data),
            initial = 1,
            width = 400
        )
        if (display) assign("showmerequest", 1, envir = .GlobalEnv)
        requete <- new("RequeteODBC")
        requete@baseODBC <- get(object@baseODBC)
        requete@open <- TRUE
        t1 <- Sys.time()
        for (i in 1:nrow(object@data)) {
            info <- sprintf("%d%% ecrit", round(100 * i / nrow(object@data)))
            setWinProgressBar(progres, value = i, label = info)
            if (!is.na(object@data[i, newcolumn])) {
                requete@sql <- paste("UPDATE ", object@schema, ".", object@table,
                    " SET ", newcolumn,
                    "=", object@data[i, newcolumn],
                    " WHERE ",
                    object@prkey, " = ",
                    object@data[i, object@prkey],
                    ";",
                    sep = ""
                )
                requete <- connect(requete)
            }
        } # end for
        print(Sys.time() - t1)
        if (display) remove("showmerequest", envir = .GlobalEnv)
        close(progres)
        odbcCloseAll()
    }
    drop_column <- function() {
        cat("suppression de la colonne\n")
        requete <- new("RequeteODBC")
        requete@baseODBC <- get(object@baseODBC)
        requete@sql <- paste("ALTER TABLE ", object@schema, ".", object@table, " DROP COLUMN ", newcolumn, sep = "")
        requete <- connect(requete)
    }
    # main part of the function below
    if (class(newcolumn) != "character") stop("newcolumn must be a character")
    if (class(newcolumntype) != "character") stop("newcolumntype must be a character")
    if (!newcolumn %in% names(object@data)) stop(paste(newcolumn, "is not in the object@data"))
    requete <- new("RequeteODBC")
    requete@baseODBC <- get(object@baseODBC)
    requete@sql <- paste("SELECT * FROM ", object@schema, ".", object@table, " limit 1", sep = "")
    requete <- connect(requete)
    if (newcolumn %in% names(requete@query)) {
        if (askbeforefill) {
            confirmDialog(
                paste("La colonne", newcolumn, "existe deja dans la base, voulez-vous remplacer les valeurs ?"),
                handlerok <- function(h, ...) {
                    confirmDialog(
                        paste("Validez pour remplir la colonne", newcolumn, " (annuler= supprimer, creer et remplir la colonne) ?"),
                        handlerok <- function(h, ...) {
                            fill_column() # called as it has been chosen to "replace the table"										fill_column() # called as it has been chosen to "replace the table"
                            dispose(h$obj)
                        },
                        handlercancel <- function(h, ...) {
                            drop_column()
                            create_column() # called as it has been chosen to "replace the table"
                            fill_column() # called as it has been chosen to "replace the table"
                            dispose(h$obj)
                        }
                    )
                    dispose(h$obj)
                },
                handlercancel <- function(h, ...) {
                    # called as it has been chosen to "replace the table"
                    dispose(h$obj)
                }
            )
        } else { # the user don't want to ask before filling in the column
            fill_column()
        }
    } else {
        create_column()
        fill_column()
    }
})
