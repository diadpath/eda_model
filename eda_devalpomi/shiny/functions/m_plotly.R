# op_id.="978fe84f-a337-490e-b674-ad283f9522e8"
getdam <-function(ldeval, op_id.){
  tablehppdam <- 	 ldeval$tablemortalitydam %>% 
      filter(op_id_pere==op_id.) 
  return(tablehppdam)		
}

getdamorigin <-function(ldeval_origin, op_id.){
  tablehppdamorigin <- 	 ldeval_origin$tablehppdbeel %>% filter(op_id==op_id.) %>%
    filter(is.na(op_op_id)) 
   return(tablehppdamorigin)		
}

plotly_base <- function(..., ggplot = FALSE, color = I(PRIMARY), dark_mode) {
  if (! dark_mode %in% c("light","dark")) stop("Dark mode should be light or dark")
  plot_func <- if (ggplot) ggplotly else plot_ly
  options(warn = -1)
  browser()
  plot_func(..., color = color) %>%
      plotly::config(displayModeBar = FALSE) %>%
      plotly::layout(
          font = list(
              family = "Open Sans",
              color = if (dark_mode == "dark") "white" else "#1D1F21"
          ),
          plot_bgcolor = "transparent",
          paper_bgcolor = "transparent"
      )
  options(warn = -1)
}

# this function works on a single dam and extract flows from that dam
# TODO change color I(PRIMARY)
# TODO adapt to sat
funplotly_flow <- function(ldeval, ldeval_origin, op_id., espece.,dark_mode){
  tablehppdam <- getdam(ldeval, op_id.) # 1 line
  tablehppdamorigin <- getdamorigin(ldeval_origin, op_id.) # 1 line ... more columns
  if (nrow(tablehppdamorigin)!=1) stop ("check funplotly_flow, tablehppdamorigin should be 1 line")
  if (espece. == "eel") nameQ <- "segment_q_10" else  nameQ <- "segment_q_03"
  if (espece. == "eel") name_prefixQ <- "segment_q_1004_" else  name_prefixQ <- "segment_q_0305_"
  tableflow <- tablehppdam %>% dplyr::select(starts_with(nameQ)) %>%
      pivot_longer(everything(),names_prefix=name_prefixQ,names_to="Quantile", values_to="Q") %>%
      mutate(Q=round(Q))
  tableflow$Qpreserved <- tablehppdam$prop_preserve
  Qequipement <- tablehppdamorigin$hpp_turb_max_flow
  flow_without_Qpreserved <- pmax(tableflow$Q-tableflow$Qpreserved,0)
  tableflow$Q_turbine <- pmin(flow_without_Qpreserved,Qequipement) 
  tableflow$Q_spill <- tableflow$Q-tableflow$Q_turbine
  tableflow <- tableflow %>% dplyr::select("Quantile","Q_turbine","Q_spill")%>%
      pivot_longer(cols=starts_with("Q_"),names_prefix="Q_",names_to="Path", values_to="Q")
  g <- ggplot(tableflow, aes(Quantile, Q)) +
      geom_col(aes(fill=Path)) +
      scale_fill_manual(values=c(I(PRIMARY), I(SECONDARY)))
  if (dark_mode=="light") g <- g + theme_light() else g <- g+ dark_theme_gray()
  p <- plotly_base(g, ggplot=TRUE, dark_mode=dark_mode) 
  return(p)
}
# this function works on a single dam and extract size structure from that dam
# this is not called for sat
funplotly_sizeeel <- function(ldeval_origin, op_id., dark_mode){
  tablehppdam <- getdamorigin(ldeval_origin, op_id.)
  
  tablesilver <- bind_rows(
          tablehppdam %>% dplyr::select(starts_with("cnmale")) %>%
              pivot_longer(everything(),names_prefix="cnmale",names_to="Size_class", values_to="cumNsilver") %>%
              mutate(sex="male"), 
          tablehppdam %>% dplyr::select(starts_with("cnfemale")) %>%
              pivot_longer(everything(),names_prefix="cnfemale",names_to="Size_class", values_to="cumNsilver") %>%
              mutate(sex="female")
      ) %>%
      mutate(cumNsilver=round(cumNsilver))
  g <- ggplot(tablesilver, aes(Size_class, cumNsilver, fill=sex)) +
      geom_col() +      
      scale_fill_manual(values=c("male"=I(PRIMARY),"female"=I(SECONDARY)))+
      ggtitle("Size structure of dowstream migrants")
  if (dark_mode=="light") g <- g + theme_light() else g <- g+ theme_dark()
  p <-  plotly_base(g,ggplot=TRUE, dark_mode=dark_mode)
  return(p)
}

# this function works on a single dam and extract sex ratio from that dam
# this is not called for sat
funplotly_sexeel <- function(ldeval_origin, op_id.,dark_mode){
  tablehppdam <- getdamorigin(ldeval_origin, op_id.)
  segment <- tablehppdam$idsegment
  cumNsilver <- bind_rows(
          tablehppdam %>% dplyr::select(starts_with("cnmale")) %>%
              pivot_longer(everything(),names_prefix="cnmale",names_to="Size_class", values_to="cumNsilver") %>%
              mutate(sex="male"), 
          tablehppdam %>% dplyr::select(starts_with("cnfemale")) %>%
              pivot_longer(everything(),names_prefix="cnfemale",names_to="Size_class", values_to="cumNsilver") %>%
              mutate(sex="female")
      ) %>% group_by(sex) %>%
      dplyr::summarize(cumNsilver=sum(cumNsilver)) %>%
      mutate(cumNsilver=round(cumNsilver))
  colors <- c(I(PRIMARY),I(SECONDARY))
  fig <- plotly_base(cumNsilver, 
      labels = ~sex, 
      values = ~cumNsilver, 
      type = 'pie',  
      textposition = 'inside',
      textinfo = 'label+percent',
      insidetextfont = list(color = '#FFFFFF'),
      hoverinfo = 'text',
      text = ~paste('cumulated number of eels', cumNsilver),
      marker = list(colors = colors),
      #    line = list(color = I, width = 1)),
      #The 'pull' attribute can also be used to create space between the sectors
      showlegend = FALSE,
      dark_mode = dark_mode)
  fig <- fig %>% layout(title = paste("<b>",'Sex ratio at segment ',segment, "</b>"),
      xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
      yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE))			
  fig
}

## tablemortalitydam <- gt2_envir$gt2list[[basin.]][[repartition.]][[migration.]][[model_missing.]][["tablemortalitydam"]] 
# op_id_pere. <- "978fe84f-a337-490e-b674-ad283f9522e8"
#
# this function works on a single dam and extract sex ratio from that dam
funplotly_flowmortality <- function(ldeval, op_id., migration., espece., dark_mode, mf){
  if (espece. == "eel") nameQ <- "segment_q_10" else  nameQ <- "segment_q_03"
  if (espece. == "eel") name_prefixQ <- "segment_q_1004_" else  name_prefixQ <- "segment_q_0305_"
  ouou <- ldeval$tablemortalitydam %>% dplyr::filter(op_id_pere==op_id.) %>%
      dplyr::select(mode , starts_with("mortality_q_1004_")) %>%
      pivot_longer(starts_with("mortality_q_1004_"),
          names_prefix="mortality_q_1004_",
          names_to="Quantile", 
          values_to="mortality_rate") %>%
      mutate(Quantile=as.numeric(Quantile))	
  ouou <- inner_join(ouou,
      mf %>% filter(loc==migration.),
      by=c("Quantile"="Q"))
  ouou$text <- str_c("quantile flow ", as.numeric(ouou$Quantile)/100, "\n percentage migration ",round(ouou$Percentage*100),"%" )
  
  
  fig <- plotly_base(ouou, 
      x = ~Quantile, 
      y = ~mortality_rate, 
      type = 'bar',
      text =  ~text, #,
      #marker = list(color = 'rgb(158,202,225)',
      #    line = list(color = 'rgb(8,48,107)',width = 1.5)),
      dark_mode=dark_mode
  )
  fig <- fig %>% layout(title = "Mortality rates ~ Quantile flow",
      xaxis = list(title = "Quantile flow"),
      yaxis = list(title = "Mortality rate"))
  
  fig
}