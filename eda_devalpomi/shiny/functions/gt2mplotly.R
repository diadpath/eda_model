# op_id.="978fe84f-a337-490e-b674-ad283f9522e8"
getdam <-function(op_id.){
	tablehppdam <- 	 gt2_envir$gt2list$tablehppdbeel %>% 
			filter(op_id==op_id.) 
	return(tablehppdam)		
}



gt2mflow <- function(op_id.){
	tablehppdam <- getdam(op_id.)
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
	return(g)
}

gt2msizeeel <- function(op_id.){
	tablehppdam <- getdam(op_id.)
	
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
	return(g)
}


gt2msexeel <- function(op_id.){
	tablehppdam <- getdam(op_id.)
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
			fig <- plot_ly(cumNsilver, labels = ~sex, values = ~cumNsilver, type = 'pie',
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
gt2flowmortality <- function(op_id., tablemortalitydam, loc.="Vilaine"){
	ouou <- tablemortalitydam %>% dplyr::filter(op_id_pere==op_id.) %>%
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
	
	
	fig <- plot_ly(ouou, x = ~Quantile, y = ~mortality_rate, type = 'bar', text =  ~text,
			marker = list(color = 'rgb(158,202,225)',
					line = list(color = 'rgb(8,48,107)',
							width = 1.5)))
	fig <- fig %>% layout(title = "Mortality rates ~ Quantile flow",
			xaxis = list(title = "Quantile flow"),
			yaxis = list(title = "Mortality rate"))
	
	fig
}