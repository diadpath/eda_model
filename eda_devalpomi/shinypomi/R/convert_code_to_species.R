

# this function is used to convert code in the shiny app (sat, eel)
# to the names used in dbeel_view_pass
convert_code_to_species <- function(code){
  case_when(code == "sat" ~ "saumon",
            code == "eel" ~ "anguille",
            code == "ala" ~ "alose",
            code == "lpm" ~ "lamproie",
            .default = "STOP THIS IS WRONG")
}
