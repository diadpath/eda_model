# 
# scenario <- data.frame(name = c("scenario 1", "scenario 2", "Effacement total"),
#                        density = c(2,8,10),
#                        number = c(2000,8000,10000))
# plotly_gain(scenario)


plotly_gain <- function(scenario, title = "TODO",  color = I(PRIMARY), dark_mode){
  plot_ly(scenario,  type = 'bar', 
          x = ~ name,
          y = ~ number,
          text = ~ density,
          color = color,
          name = "", 
          hovertemplate = paste('%{x}', '<br>density: %{text}<br>'),
          texttemplate = '%{y}', textposition = 'outside'
          ) |>
  layout(title = title, uniformtext=list(minsize=8, mode= 'hide')) |>
  plotly::config(displayModeBar = FALSE) %>%
    plotly::layout(
      font = list(
        family = "Open Sans",
        color = if (dark_mode == "dark") "white" else "#1D1F21"
      ),
      plot_bgcolor = "transparent",
      paper_bgcolor = "transparent"
    )
}

