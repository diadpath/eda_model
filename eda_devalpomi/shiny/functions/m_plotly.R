# op_id.="978fe84f-a337-490e-b674-ad283f9522e8"
getdam <-function(ldeval, op_id.){
  tablehppdam <- 	 ldeva$tablehppdbeel %>% 
      filter(op_id==op_id.) 
  return(tablehppdam)		
}

plotly_base <- function(..., ggplot = FALSE, color = I(PRIMARY)) {
  plot_func <- if (ggplot) ggplotly else plot_ly
  plot_func(..., color = color) %>%
      plotly::config(displayModeBar = FALSE) %>%
      plotly::layout(
          font = list(
              family = "Open Sans",
              color = if (input$dark_mode == "dark") "white" else "#1D1F21"
          ),
          plot_bgcolor = "transparent",
          paper_bgcolor = "transparent"
      )
}

# this function works on a single dam and extract flows from that dam
# TODO change color I(PRIMARY)
funplotly_flow <- function(ldeval, op_id.){
	tablehppdam <- getdam(ldeval, op_id.)
	tableflow <- tablehppdam %>% dplyr::select(starts_with("segment_q_")) %>%
			pivot_longer(everything(),names_prefix="segment_q_1004_",names_to="Quantile", values_to="Q") %>%
			mutate(Q=round(Q))
	tableflow$Qpreserved <- tablehppdam$hpp_reserved_flow
	Qequipement <- tablehppdam$hpp_turb_max_flow
	flow_without_Qpreserved <- pmax(tableflow$Q-tableflow$Qpreserved,0)
	tableflow$Q_turbine <- pmin(flow_without_Qpreserved,Qequipement) 
	tableflow$Q_spill <- tableflow$Q-tableflow$Q_turbine
	tableflow <- tableflow %>% dplyr::select("Quantile","Q_turbine","Q_spill")%>%
			pivot_longer(cols=starts_with("Q_"),names_prefix="Q_",names_to="Path", values_to="Q")
	g <- ggplot(tableflow, aes(Quantile, Q)) +
			geom_col(aes(fill=Path)) +
			scale_fill_manual(values=c(navysudo_scale[1], navysudo_scale[5]))
			theme_bw()
   p <- plotly_base(g, ggplot=TRUE) 
   return(p)
}
# this function works on a single dam and extract size structure from that dam
funplotly_sizeeel <- function(ldeval, op_id.){
	tablehppdam <- getdam(ldeval, op_id.)
	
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
			theme_bw() +
			scale_fill_manual(values=c("male"=bluesudo,"female"=orangesudo))+
			ggtitle("Size structure of dowstream migrants")
	p <-  plotly_base(g,ggplot=TRUE)
  return(p)
}

# this function works on a single dam and extract sex ratio from that dam
funplotly_sexeel <- function(ldeval, op_id.){
	tablehppdam <- getdam(ldeval, op_id.)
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
			colors <- c(orangesudo,bluesudo)
			fig <- plotly_base(cumNsilver, labels = ~sex, values = ~cumNsilver, type = 'pie',  # TODO check if using plotly_base instead of plot_ly has worked
					textposition = 'inside',
					textinfo = 'label+percent',
					insidetextfont = list(color = '#FFFFFF'),
					hoverinfo = 'text',
					text = ~paste('cumulated number of eels', cumNsilver),
					marker = list(colors = colors,
							line = list(color = '#FFFFFF', width = 1)),
					#The 'pull' attribute can also be used to create space between the sectors
					showlegend = FALSE)
			fig <- fig %>% layout(title = paste("<b>",'Sex ratio at segment ',segment, "</b>"),
					xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
					yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE))			
			fig
}

## tablemortalitydam <- gt2_envir$gt2list[[basin.]][[repartition.]][[migration.]][[model_missing.]][["tablemortalitydam"]] 
# op_id_pere. <- "978fe84f-a337-490e-b674-ad283f9522e8"
#
# this function works on a single dam and extract sex ratio from that dam
funplotly_flowmortality <- function(ldeval, op_id.){
  
	ouou <- ldeval$tablemortalitydam %>% dplyr::filter(op_id_pere==op_id.) %>%
			dplyr::select(mode , starts_with("mortality_q_1004_")) %>%
			pivot_longer(starts_with("mortality_q_1004_"),
					names_prefix="mortality_q_1004_",
					names_to="Quantile", 
					values_to="mortality_rate") %>%
			mutate(Quantile=as.numeric(Quantile))	
	ouou <- inner_join(ouou,
			mf %>% filter(loc==loc.),
			by=c("Quantile"="Q"))
	ouou$text <- str_c("quantile flow ", as.numeric(ouou$Quantile)/100, "\n percentage migration ",round(ouou$Percentage*100),"%" )
	
	
	fig <- plotly_base(ouou, x = ~Quantile, y = ~mortality_rate, type = 'bar', text =  ~text,
			marker = list(color = 'rgb(158,202,225)',
					line = list(color = 'rgb(8,48,107)',
							width = 1.5)))
	fig <- fig %>% layout(title = "Mortality rates ~ Quantile flow",
			xaxis = list(title = "Quantile flow"),
			yaxis = list(title = "Mortality rate"))
	
	fig
}