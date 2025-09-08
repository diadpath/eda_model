# 
# scenario <- data.frame(name = c("scenario 1", "scenario 2", "Effacement total"),
#                        density = c(2,8,10),
#                        number = c(2000,8000,10000))
# plotly_gain(scenario)


plotly_gain <- function(scenario, title = "TODO"){
  plot_ly(scenario,  type = 'bar', 
          x = ~ name,
          y = ~ density,
          text = ~ number,
          name = "", 
          hovertemplate = paste('%{x}', '<br>Number: %{text:.2s}<br>'),
          texttemplate = '%{y:.2s}', textposition = 'outside'
          ) %>%
  layout(title = title, uniformtext=list(minsize=8, mode= 'hide'))
}

