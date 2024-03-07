#' @title BaseEdaRiosRiversegmentsNondendritic class
#' @note daughter class of BaseEdaRiosriversegments. The class handles nondendritic
#' river networks, i.e. networks that diverge both downstream and upstream.
#' @author Torbjörn säterberg \email{torbjorn.saterberg@slu.se}
#  Inherited slots
#' @slot zonegeo "character" the area of the Rios selected for the analysis (France, Spain, Portugal, Sweden or All)
#' @slot emu  A vector of emu.
#' @slot basin A vector of basins.
#' @slot joinschema "character" the schema to join with the Rios inherited from BaseEdaRios
#' @slot jointable "character" the table to join with the Rios inherited from BaseEdaRios
#' @slot traveled_segments the vector of all segments traveled when getting upstream in the rivers inherited from BaseEdaRios
#' @slot shp  shape of rivers
#' @slot data="data.frame" inherited from BaseEda
#' @slot schema "character" the schema name of the table inherited from BaseEda
#' @slot table the name of the table to load inherited from BaseEda
#' @slot prkey the primary key of the table to load inherited from BaseEda
#  New slots in BaseEdaRiosRiversegmentsNondendritic class
#' @slot datadam "data.frame" the data from the dam
#' @slot dam_rn_dwn  table joining each dam with the dam downstream
#' @slot shpdam  shape of dams
#' @example object=new("BaseEdaRiosRiversegmentsNondendritic")
setClass(
  Class = "BaseEdaRiosRiversegmentsNondendritic",
  representation = representation(),
  prototype = prototype(),
  contains = "BaseEdaRiosRiversegments" # inherit from this class
)


#' load method for BaseEdaRiosRiversegmentsNondendritic , this method has
#' been developped to load data for "non-standard" divergent river networks
#' @returnType Object of class BaseEdaRiosRiversegmentsNondendritic
#' @return BaseEda
#' @author Torbjörn Säterberg \email{torbjorn.saterberg@slu.se}
#' @example
#' object=new('BaseEdaRiosRiversegmentsNondendritic', baseODBC = "baseODBCrios", 
#' schema = "sweden", table = "rn", basin="35000", shp="geom", prkey = "idsegment",
#' zonegeo = 'Sweden')
setMethod(
  "loaddbnondendritic",
  signature=signature("BaseEdaRiosRiversegmentsNondendritic"),
  definition = function(object) {
    cat(paste0(
      "Calling loaddnondendritic method for",
      " zonegeo :", paste(object@zonegeo, collapse = ","),
      ", emu:", paste(object@emu,  collapse = ","),
      ", basin:", paste(object@basin,  collapse = ","),
      "\n"
    ))
   
    ##############################
    # Open a database connection #
    ############################## 
    con <- DBI::dbConnect(
      drv = RPostgres::Postgres(),
      host = getOption("eda.host"),
      dbname = getOption("eda.dbname"),
      user = getOption("eda.user"),
      password = getOption("eda.password")
    )
    on.exit(dbDisconnect(con)) #the expression given as its argument as needing to be executed when the current function exits (either naturally or as the result of an error). 
    
    #############
    # load data #
    #############
    # name of the layer according to zonegeo
    schema <- tolower(object@zonegeo)
    table  <- "rn"
    table2 <- "rna"
    basin <- object@basin
    emu <- object@emu
    key = object@prkey
    
    # if there is a zonegeo, currently we can select only data in France, Spain and Portugal
    if (object@zonegeo == "Sweden") {
      zone= c('SW','FI','NO')
    } else { 
      level_key <-
        c(
          "France" = "FR",
          "Spain" = "SP",
          "Portugal" = "PT"
        )
      zone <- dplyr::recode(object@zonegeo,!!!level_key)
    } 
    
    
    # query the where clause serves nothing but this way I have two and clauses
    select <-
      glue::glue_sql(
        "SELECT
        r.{`key`},
        r.source,
        r.target,
        r.nextdownidsegment,
        r.lengthm,
        r.path,
        r.isfrontier,
        r.issource,
        r.seaidsegment,
        r.issea,
        r.isendoreic,
        r.country,
        r.fictitious,
        r.divergence,
        r.isinlandoutlet,
        r1.shreeve,
        r1.strahler,
        r1.shreeve,
        r1.surfaceunitbvm2,
        r1.distancesourcem
        FROM {`schema`}.{`table`} r
				JOIN {`schema`}.{`table2`} r1 ON r.{`key`}=r1.{`key`}
				WHERE country in ({zone*})",
				.con=con)
  
        # Add filters
    if (length(basin) == 0) {
      and1 <- SQL('')# to avoid SQL statement of length 0
    }else{
      and1 <-  glue::glue_sql(" AND basin in ({basin*})", .con=con)    
    }
    if (length(emu)==0){
      and2 <- SQL('')
    }else{
      and2 <-  glue::glue_sql(" AND emu in ({emu*})", .con=con)    
    }
    query <- glue::glue_sql(select,and1,and2)            
    
    object@data <- DBI::dbGetQuery(con,query)
    dbDisconnect(con)
    return(object)      
    
  }
)


#' Stream order calculation for BaseEdaRiosRiversegmentsNondendritic class. This
#' routing algorithm starts at river sources and calculates river order as the 
#' network accumulates towards the sea. It specifically handles the case of 
#' downstream divergence(aka. river bifurcations).   
#' @returnType Object of class BaseEdaRiosRiversegmentsNondendritic
#' @return BaseEda
#' @author Torbjörn Säterberg \email{torbjorn.saterberg@slu.se}
#' @example
#' object=new('BaseEdaRiosRiversegmentsNondendritic', baseODBC = "baseODBCrios", 
#' schema = "sweden", table = "rn", basin="35000", shp="geom", prkey = "idsegment",
#' zonegeo = 'Sweden')
setMethod(
  "stream_order_nondendritic",
  signature=signature("BaseEdaRiosRiversegmentsNondendritic"),
  definition = function(object) {
    cat(paste0(
      "Calling stream_order_nondendritic method for",
      " zonegeo :", paste(object@zonegeo, collapse = ","),
      ", emu:", paste(object@emu,  collapse = ","),
      ", basin:", paste(object@basin,  collapse = ","),
      "\n"
    ))

    # extract data
    rn <- object@data
    
    # idsegments and shreve order
    idsegment <- rn$idsegment
    tab <- table(rn$source[rn$issource])
    tab <- data.frame(source=as.numeric(names(tab)), # source nodes
                      shreve=1/as.numeric(tab)) # nb of segments starting from source nodes(potential divergence at source)
    shreve <- rep(0,nrow(rn)) # init empty vector
    shreve[rn$source %in% tab$source] <- tab$shreve[match(rn$source,tab$source,nomatch=0)] # fill in values
    
    
    # source and target nodes in river network
    source <- rn$source
    target <- rn$target
    
    # river outlets(nodes at sea border and nodes where river flows into another basis(should not happen due to definition, nevertheless it does!!)) 
    seanodes <- target[rn$issea]
    inlandoutletnodes <- target[rn$isinlandoutlet]
    
    # inits (source and targe nodes of source segments)
    snode <- source[rn$issource] # startnode of current segment 
    tnode <- target[rn$issource] # endnode of current segment
    i <- 0 # counter
    
    while (sum(shreve!=0)!=nrow(rn)){
      print(i <- i+1)
      n1 <- table(tnode) # number of segments flowing  nodes in target
      n2 <- table(target[target%in%tnode])
      
      iaidx <- tnode[tnode%in%names(n1[n1!=n2])]
      aidx <- as.numeric(names(n1[n1==n2])) # active nodes(test if target nodes are just used by current segments)
      
      # update shreve
      shreve_temp <- tapply(shreve[(target%in%aidx) & !(target%in%seanodes) & !(target%in%inlandoutletnodes)],
                            target[(target%in%aidx) & !(target%in%seanodes) & !(target%in%inlandoutletnodes)], 
                            sum)
      shreve_temp <- data.frame(nodeid=as.numeric(names(shreve_temp)),
                                shreve=as.numeric(shreve_temp))
      
      # now.... start downstream
      snode <- shreve_temp$nodeid
      
      tab <- table(source[source %in% snode])
      tab <- data.frame(nodeid=as.numeric(names(tab)), # source nodes
                        div=as.numeric(tab)) # nb of segments starting from source nodes
      
      # divide temporary shreve calculation by potential river divergence
      
      if(length(shreve_temp$shreve)!=length(tab$div)) {
        print("error!! length of vectors differ. Correct data.")
        break
      }else{
      shreve_temp$shreve <- shreve_temp$shreve/tab$div
      }
      shreve[source %in% snode] <- shreve_temp$shreve[match(source,snode,nomatch=0)]
      
      tnode <- c(target[source %in% snode],iaidx)
#      snode <- tnode # start from downstream node
#      rios$source %in% snode 
      
    }
    
    #-------------------------#
    # plot (for development)  #
    #-------------------------#
    # object<-loadshp(object) 
    # shp<-merge(object@shp,data.frame(idsegment,shreve),by="idsegment")
    # p <- c(0, 1, 5, 10, 50, 90, 100)/100
    # int <- unique(quantile(shp$shreve,p))
    # colfnc <- colorRampPalette(c('pink', 'darkred','black'))
    # plot(shp[c("shreve")],pal=colfnc(length(int)-1),breaks=as.numeric(int),lwd=2)	

}
