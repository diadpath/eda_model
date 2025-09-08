fun_tableau_ouvrage_rank <- function(resinit, selected_dam=NULL, params.){
  # fn_dataset_model ne filtre pas les derni�res ann�es sur datadam, seulement
  # au moment du calcul de cumul sur le r�seau hydrographique.
  # pour le moment je choisis de laisser comme �a et de faire le filtre dans le tableau.
  # Note : la fonction   m_create_dam_layer fait pareil :  inner_join(filter(dam_rios_sub.@datadam,is_latest_period), by = join_by(op_id)) |>
  table_dam <- resinit$dam_rioss@datadam |> 
    filter(is_latest_period) |>
    left_join(
      resinit$dam_rioss@dbeel_view_pass |> 
        filter(species == params.$species) |> 
        select(-all_of(c("id_original", "op_id"))),
      by = join_by(ob_id)
    ) 
  table_dam <- table_dam  |>	
    arrange(desc(size)) |>
    select(id_original,op_placename, size, rank_dist, perc_flow, rank, po_obstruction_height,hpred,ouv_avis_tech_global_id, ouv_date_avis,ouv_conformite_montaison,ouv_conformite_devalaison,         
           ouv_commentaire_chute_bdoe,ref_commentaire_sous_type_roe,h_chute_date_mesure, source_h_chute,ouv_type_evt,                      
           ,commentaire_maj_h_chute) |>	
    rename("Ouvrage"="op_placename",
           "Code ROE" ="id_original",
           "Production Juv"= "size",
           "hauteur" ="po_obstruction_height", 
           "Hauteur pred."="hpred")	
    DT::datatable(
      table_dam,
      rownames=FALSE, 
      extensions = 'AutoFill',
      #extensions = "Buttons",
      #fillContainer = TRUE, # to be able to fill containers, DT has its own mechanism
      style = "bootstrap", #2023 will make the table in dark mode
      options=list(
        #scroller = TRUE,
        #scrollX = TRUE,
        #							scrollY = "500px",
        #							#lengthMenu=list(c(-1,5,20,50),c("All","5","20","50")),
        selection = "single", # for click event in table
        stateSave = TRUE, # for click event in table
        "pagelength"=-1,
        dom= "Blfrtip"#,
        #							buttons=list(
        #									list(extend="excel",
        #											filename = paste0(espece,"_",basin,"_",repartition,"_", migration,"_", model_missing,"_",Sys.Date())))
      ))     |>
    DT::formatRound(columns=c("Production Juv", "perc_flow", "Hauteur pred."), digits=c(2,2,2)) |>
    formatStyle('Production Juv', 
                target='cell', 
                background = styleColorBar(range(table_dam$"Production Juv", na.rm=T), I(SECONDARY)),
                color =styleInterval(300, c("black", "grey")),
                backgroundSize = '98% 88%',
                backgroundRepeat = 'no-repeat',
                backgroundPosition = 'center')
  
  # if (!is.null(selected_dam)){
  #   selected_id_original <- table_hpp[table_hpp$op_id==selected_dam,"id_original"]%>%pull()
  #   mortalitytable <- mortalitytable %>%
  #     formatStyle('Code ROE', target = 'row', 
  #                 backgroundColor = styleEqual(table_hpp$id_original,
  #                                              ifelse(table_hpp$id_original==selected_id_original,I(DANGER),' ')))	 
  #   
  # }
  # mortalitytable
}

eel_mortality_size<-function(
    Dr,
    Q,
    N,
    H,
    QND,
    size,
    typ=c("Kaplan","Francis","Pelton","Ichtyocompatible"))
{
  # --- initial tests -----------------------------------------
  
  typ[is.na(typ)]<-"NA"
  if (! all(typ%in%c("Kaplan","Francis","Pelton","Ichtyocompatible"))) 
    warning(sprintf("typ %s not processed, should be one of 'Kaplan', 'Francis', 'Pelton', 'Ichtyocompatible'", 
                    unique( typ[!typ%in%c("Kaplan","Francis","Pelton","Ichtyocompatible")])))
  QND[is.na(QND)]<-"NA"
  if (! all(QND%in%c("QND","QN","ND","NA"))) {
    warning(sprintf("QND %s not processed, should be one of 'QND','QN','ND'", 
                    unique(QND[!QND%in%c("QND","QN","ND")])))
  }
  if (size>1) warning("Size >1 : size should be provided in meter")
  # --- Check types -----------------------------------------	
  M <- rep(NA,length(typ))
  indexk <- typ=="Kaplan" & !is.na(typ)
  indexf <- typ=="Francis" & !is.na(typ)
  indexp <- typ=="Pelton" & !is.na(typ)
  indexi <- typ=="Ichtyocompatible" & !is.na(typ)
  
  # --- Kaplan ------------------------------------------------
  idxQND  <-  QND=="QND"
  idxQN  <-  QND=="QN"
  idxND  <-  QND=="ND"
  if (sum(indexk&idxQND)>0) 
    M[indexk&idxQND] <- pmin(100,12.42*size^1.36*Q[indexk&idxQND]^-0.22*Dr[indexk&idxQND]^-0.10*N[indexk&idxQND]^0.49)
  if (sum(indexk&idxQN)>0) 
    M[indexk&idxQN] <- pmin(100,6.59*size^1.63*Q[indexk&idxQN]^-0.24*N[indexk&idxQN]^0.63)
  if (sum(indexk&idxND)>0) 
    M[indexk&idxND] <- pmin(100,4.67*size^1.53*Dr[indexk&idxND]^-0.48*N[indexk&idxND]^0.6)
  # ---  Francis -----------------------------------------------
  if (sum(indexf)>0)
    M[indexf]  <-  
    100*sin((pi/180)*pmin(90,-17.98 + 45.62 *  H[indexf]^0.181 * Dr[indexf]^-0.207 * size^0.224))^2
  # --- Pelton --------------------------------------------------
  if (sum(indexp)>0)
    M[indexp] <- 100
  # --- ichtyocompatible ----------------------------------------
  if (sum(indexi)>0)
    M[indexi] <- 0	
  return(M)
}
