plotly_base <- function(..., ggplot = FALSE, color = I(PRIMARY), dark_mode) {
  if (! dark_mode %in% c("light","dark")) stop("Dark mode should be light or dark")
  plot_func <- if (ggplot) ggplotly else plot_ly
  options(warn = -1) # there is a FALSE warning message.
  p <-plot_func(..., color = color) %>%
    plotly::config(displayModeBar = FALSE) %>%
    plotly::layout(
      font = list(
        family = "Open Sans",
        color = if (dark_mode == "dark") "white" else "#1D1F21"
      ),
      plot_bgcolor = "transparent",
      paper_bgcolor = "transparent"
    )
  options(warn = 0)
  p
}