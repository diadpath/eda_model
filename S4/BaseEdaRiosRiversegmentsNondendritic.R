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
  representation = representation(name_attr="character", # name of stream
                                  type_attr="character", # type of segment(e.g. channel, stream etc.) 
                                  major_types="list"), # vector identifying which type_attr to treat as major and minor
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
    name_attr=object@name_attr
    type_attr=object@type_attr
    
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
        r.{`name_attr`},
        r.{`type_attr`},
        r.isinlandoutlet,
        r.divergence,
        r.issubstream,
        r1.basin,
        r1.shreeve,
        r1.strahler,
        r1.distanceseam
        FROM {`schema`}.{`table`} r
				JOIN {`schema`}.{`table2`} r1 ON r.{`key`}=r1.{`key`}
				WHERE country in ({zone*})",
				.con=con)
  
        # Add filters
    if (length(basin)==0) {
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


#' Working on nondendritic networks using R-package Hydroloom. The function finds
#' stream order(strahler order for nondendritic networks), 
#' @returnType Object of class BaseEdaRiosRiversegmentsNondendritic
#' @return BaseEda
#' @author Torbjörn Säterberg \email{torbjorn.saterberg@slu.se}
#' @example
#' object=new('BaseEdaRiosRiversegmentsNondendritic', baseODBC = "baseODBCrios", 
#' schema = "sweden", table = "rn", basin="35000", shp="geom", prkey = "idsegment",
#' zonegeo = 'Sweden')
setMethod(
  "hydroloom_nondendritic",
  signature=signature("BaseEdaRiosRiversegmentsNondendritic"),
  definition = function(object) {
  
  # connect to database  
    con <- DBI::dbConnect(
      drv = RPostgres::Postgres(),
      host = getOption("eda.host"),
      dbname = getOption("eda.dbname"),
      user = getOption("eda.user"),
      password = getOption("eda.password")
    )
  
  # IMPORTANT!!! remove table div from database if it exists before running loop! 
  if(dbExistsTable(con,"div")){
  dbRemoveTable(con, "div")    
  }
    
  # inits for hydroloom routing algorithm    
  basin <- unique(object@data$basin)
  name_attr = object@name_attr
  type_attr = object@type_attr
  major_types=unlist(object@major_types)
  prkey=object@prkey
  
  # Initialize hydroloom names
  hnames <- c("id","lengthm") # hydroloom need to define names for ids etc.
  names(hnames) <- c(prkey,"lengthm")
  hydroloom_names(hnames,clear=FALSE)
  
 
  if(length(basin)==0){
    print('Basins must be defined/provided!')
    return()
  }
  
  # loop over basins 
  for (i in 1:length(basin)) {
    
    # load river basin data(geometry and useful data)
    object@basin <- basin[i] # TO DO!! add basin to object after loop
    object <- loadshp(object)
    rn <- inner_join(object@shp,
                     object@data[object@data$basin==basin[i],c(prkey,name_attr,type_attr,"lengthm","source","target","issea")],
                     by=prkey)
    rn$length_km <- rn$lengthm/1000 # km per segment needed for distance calculations
    
    # convert to hydroloom class
    rn <- hy(rn)
    
    # make a hydroloom flow net using spatial information(This is slow and for some reason it is not possible to use provided to and fromnodes in later calculations)
    flow_net <- rn |>
      make_attribute_topology(min_distance = 5) |> # maximum distance between end and startnodes
      make_node_topology(add_div = TRUE) |>
      left_join(rn, by = "id")
    
    # test if the network is dendritic(ids of all "fromnodes" should then be unique)
    if(sum(length(unique(flow_net$fromnode)))==sum(length(flow_net$fromnode))){
      
      # calculate rn characters
      flow_net_feat <- flow_net |> 
        add_toids(return_dendritic = FALSE) |>
        add_streamorder() |>
        add_pathlength()  # no divergences in this basin therefore just add toids
      
      # write temporary table(div) to database
      dbWriteTable(con, "div", 
                   data.frame(id=flow_net_feat$id, 
                              nextdownidsegment=flow_net_feat$toid,
                              divergence=0, # no divergences in this basin
                              isinlandoutlet= 
                                (!flow_net_feat$tonode %in% flow_net_feat$fromnode) & !flow_net_feat$issea,
                              strahler=flow_net_feat$stream_order,
                              distanceseam=flow_net_feat$pathlength_km*1000),
                              append=TRUE)
    } else {

      
      # Find divergences(bifurcations) and calculate rn characters
      flow_net_feat <- add_divergence(flow_net, 
                                   coastal_outlet_ids = flow_net$id[flow_net$issea], 
                                   inland_outlet_ids = flow_net$id[(!flow_net$tonode %in% flow_net$fromnode) & !flow_net$issea], 
                                   name_attr = name_attr, 
                                   type_attr = type_attr, 
                                   major_types = major_types) |>
        add_toids(return_dendritic = TRUE) |> 
        add_streamorder() |>
        add_pathlength()

      # Write to temporary postgres table(div)
      dbWriteTable(con, "div", 
                   data.frame(id=flow_net_feat$id, 
                              nextdownidsegment=flow_net_feat$toid,
                              divergence=flow_net_feat$divergence, # no divergences in this basin
                              isinlandoutlet= 
                                (!flow_net_feat$tonode %in% flow_net_feat$fromnode) & !flow_net_feat$issea,
                   strahler=flow_net_feat$stream_order,
                   distanceseam=flow_net_feat$pathlength_km*1000),
                   append=TRUE)    
      }      
    }  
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
  "shreve_order_nondendritic",
  signature=signature("BaseEdaRiosRiversegmentsNondendritic"),
  definition = function(object) {
    cat(paste0(
      "Calling shreve_order_nondendritic method for",
      " zonegeo :", paste(object@zonegeo, collapse = ","),
      ", emu:", paste(object@emu,  collapse = ","),
      ", basin:", paste(object@basin,  collapse = ","),
      "\n"
    ))
    
    # inits
    basins <- object@basin
    shreve_all_basins <- c()
    
    if(length(basins)==0) {
      object <- loaddbnondendritic(object)  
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
      
      # inits (source and targe nodes of source segments)
      snode <- source[rn$issource] # startnode of current segment 
      tnode <- target[rn$issource] # endnode of current segment
      i <- 0 # counter
      
      while (sum(shreve!=0)!=nrow(rn)){
        n1 <- table(tnode) # number of segments flowing  nodes in target
        n2 <- table(target[target%in%tnode])
        
        iaidx <- tnode[tnode%in%names(n1[n1!=n2])]
        aidx <- as.numeric(names(n1[n1==n2])) # active nodes(test if target nodes are just used by current segments)
        
        # update shreve
        shreve_temp <- tapply(shreve[(target%in%aidx) & !(target%in%seanodes)],
                              target[(target%in%aidx) & !(target%in%seanodes)], 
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
        }
        
        shreve_temp$shreve <- shreve_temp$shreve/tab$div
        shreve[source %in% snode] <- shreve_temp$shreve[match(source,snode,nomatch=0)]
        
        tnode <- c(target[source %in% snode],iaidx)
      }
      shreve_all_basins <- data.frame(idsegment,shreve)  
    }else{ # loop over all basins
    for(i in basins){
      print(i)
    # extract data
    object@basin <- i  
    object <- loaddbnondendritic(object)  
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
    if(any(is.na(rn$isinlandoutlet))){
      print("OBSERVE!! You may need to run Hydroloom function as there are no inlandoutlets in data")
    }
    inlandoutletnodes <- target[rn$isinlandoutlet]
    
    # inits (source and targe nodes of source segments)
    snode <- source[rn$issource] # startnode of current segment 
    tnode <- target[rn$issource] # endnode of current segment
    i <- 0 # counter
    
    while (sum(shreve!=0)!=nrow(rn)){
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
    }
    shreve <- data.frame(idsegment,shreve)
   shreve_all_basins <- rbind(shreve_all_basins,shreve)  
  }
    
    #-------------------------#
    # plot (for development)  #
    #-------------------------#
    # object<-loadshp(object) 
    # shp<-merge(object@shp,shreve,by="idsegment")
    # p <- c(0, 1, 5, 10, 50, 90, 100)/100
    # int <- unique(quantile(log10(shp$shreve),p))
    # colfnc <- colorRampPalette(c('pink', 'darkred','black'))
    # plot(shp[c("shreve")],pal=colfnc(length(int)-1),breaks=as.numeric(int),lwd=2)	

    }
    return(shreve_all_basins)
  }
)

setMethod(
  "find_sub_stream",
  signature=signature("BaseEdaRiosRiversegmentsNondendritic"),
  definition = function(object) {
      
    # connect to database  
    con <- DBI::dbConnect(
      drv = RPostgres::Postgres(),
      host = getOption("eda.host"),
      dbname = getOption("eda.dbname"),
      user = getOption("eda.user"),
      password = getOption("eda.password")
    )
    
    # IMPORTANT!!! remove table div from database if it exists before running loop! 
    if(dbExistsTable(con,"substr_temp")){
      dbRemoveTable(con, "substr_temp")    
    }
    
    # inits
    basins <- object@basin
    rn <- object@data
    substr_data <- c()
    
    for(i in 1:length(basins)){
      
      # river network for a basin
      rn_b <- rn[rn$basin==basins[i],]
      
      # river network excluding temp substream segments
      rn_bs <- rn_b[!rn_b$issubstream,] # segments that are not part of the main network
      
      # ids of sea segments 
      seasegments <- c(rn_bs$idsegment[rn_bs$issea], rn_bs$idsegment[rn_bs$isinlandoutlet])
                              
      # create a graph from adjancency list
      g <- graph_from_data_frame(rn_bs[,c("idsegment","nextdownidsegment")], directed=TRUE, vertices=NULL)
      
      # find mainstream segments(these segments both belong to )
      mainstream <- subcomponent(g,seasegments,"all")
      
      # find mainstream segments
      mainstreamsegm <- names(mainstream)
      
      if(!all(seasegments %in% mainstreamsegm)) {
        print("Seasegments are not part of compartments, error in code")
        break
      }else{
        substr_data = rbind(substr_data,
                            data.frame(idsegment=rn_b$idsegment,issubstream = !(rn_b$idsegment %in% mainstreamsegm))) # append new data
      }
    }
    
    # Write to temporary postgres table(substr_temp)
    dbWriteTable(con, "substr_temp", substr_data)  
    return(substr_data)
  }
)
