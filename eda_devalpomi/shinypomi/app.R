# pour tester ctrl F3
# options(shiny.reactlog = TRUE)

options(shiny.autoload.r = FALSE)

getusername <- function() {
    name <- Sys.info()[["user"]]
    return(name)
}
if (getusername() == "marion.legrand") {
    eda_model_path <- "D:/Documents/Projets git/eda_model"
    montepomi_path <- "D:/Documents/Projets git/montepomi"

} else {
    eda_model_path <- "C:/workspace/eda_model"
    montepomi_path <- "C:/workspace/montepomi"
}
shiny_path <- file.path(eda_model_path, "eda_devalpomi/shinypomi")
ddatawd <- file.path(eda_model_path, "eda_devalpomi/shinypomi/shinydata")
setwd(shiny_path)

source("global.R")



# Montepomi panels


# --------------------------- UI ----------------------------------------------------------

ui <- page_navbar(
    fillable = TRUE,
    fillable_mobile = TRUE,
    id = "nav",
    theme = bs_theme(
        preset = "shiny",
        primary = PRIMARY,
        secondary = SECONDARY,
        success = SUCCESS,
        warning = WARNING,
        danger = DANGER,
        font_scale = 0.8,
        base_font = c("Grandstander", "sans-serif"),
        code_font = c("Courier", "monospace"),
        heading_font = "'Helvetica Neue', Helvetica, sans-serif"
        #        base_font = font_google("Fira Sans"),
        #        code_font = font_google("Fira Code"),
        #        heading_font = font_google("Fredoka One")
    ),
    lang = "en",
    title = tags$span(
        tags$img(
            src = "hexdevalpomi.svg",
            width = "46px",
            height = "auto",
            class = "me-3",
            alt = "Shiny hex logo"
        ),
        "MONTEPOMI - DEVALPOMI"
    ),
    header = tagList(
        tags$head(tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")),
        useShinyjs(), # required for shinyjs::runjs() (scroll to selected dam in table)
        use_busy_spinner(spin = "fading-circle")
    ),
    sidebar = sidebar(width = 275, sidebar_acc), # sidebar_acc.R
    nav_spacer(),
    nav_panel(
        "devalpomi",
        accordion( 
            id = "accordion_devalpomi",
            open = c("Résumé","Bassin"),
            accordion_panel(
                "Résumé",
                #value = "accordion_panel_resume",
                uiOutput("value_boxes"),
                open = TRUE),
            accordion_panel(
                "Bassin",
                #value = "accordion_panel_bassin",
                layout_columns(
                    card_carte_mortalite, card_tableau_mortalite_ouvrage
                ),
                open = TRUE),
            accordion_panel(
                "ouvrage",
                #value = "accordion_panel_ouvrage",
                layout_columns(card_migration, 
                               navset_card_mortalite_ouvrage,
                               col_widths = c(4,8)),
                open = FALSE
            ))
    ),
    nav_panel(
        "montepomi",
        tabsetPanel(
            id = "tabsetpanel_montepomi",
            type = "pills",
            tabpanelmont1,
            tabpanelmont2,
            tabpanelmont3
        )
    ),
    nav_item(
        input_dark_mode(id = "dark_mode", mode = "light")
    ),
    selected = "montepomi"
)


server <- function(input, output, session) {
    # observer if montepomi or devalpomi tabs are open to close the
    # accordions accordingly
    observeEvent(input$nav,
        {
            if (input$nav == "montepomi") {
                accordion_panel_open(id = "sidebar_acc", c("acc_espece", "acc_bassin"), session = session)
                accordion_panel_close(id = "sidebar_acc", values = c("acc_migration", "acc_repartition", "acc_donnees"), session = session)
            } else if (input$nav == "devalpomi") {
                accordion_panel_close(id = "sidebar_acc", values = "acc_bassin", session = session)
                accordion_panel_open(
                    id = "sidebar_acc", values = c("acc_espece", "acc_migration", "acc_repartition", "acc_donnees"),
                    session = session
                )
            }
        },
        ignoreInit = TRUE
    )


    # these files are in /server
    for (file in list.files("server")) {
        source(file.path("server", file), local = TRUE, encoding = "UTF-8")$value
    }
}

shinyApp(ui = ui, server = server)
