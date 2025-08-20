# Basins


load(file.path(ddatawd, "rna.Rdata"))

# j'ai besoin de deux méthodes différentes pour sélectionner les bassins

buildbasinsloire <- rna  |> 
  filter(seaidsegment == "FR214925") |>
  fun_bv() |> 
  distinct(idbverr,seaidsegment) |> 
  mutate(basin = stringi::stri_trans_totitle(idbverr)) |>
  filter(!is.na(basin)) |> 
  arrange(basin) |> select(basin, seaidsegment)

# Sur la Bretagne, je choisis issea, et medianflowp

# pour l'édition manuelle des côtiers
# clipr::write_clip(paste("seaidsegment=",buildbasinsautres$seaidsegment[buildbasinsautres$idbverr =="COTIERS"], "~ "))

buildbasinsautres <- rna  |> 
  filter(seaidsegment != "FR214925") |>
  fun_bv() |>
  filter(idbverr != "LOIRE") |>
  filter(issea & medianflowm3ps> 3) |> 
  distinct(idbverr,seaidsegment, name) |> 
  mutate(basin = stringi::stri_trans_totitle(idbverr)) |>
  filter(!is.na(basin)) |> 
  arrange(basin) |>
  mutate(basin = case_when(
    seaidsegment == "FR200285" ~ "Rivière de Morlaix",
      seaidsegment == "FR200308" ~ "Aber",
      seaidsegment == "FR200165" ~ "Penze",
      seaidsegment == "FR208251" ~ "Aven",
      seaidsegment == "FR200930" ~ "Arguenon",
      seaidsegment == "FR200578" ~ "La Rance",
      seaidsegment == "FR210167" ~ "Rivière d'Etel",
      seaidsegment == "FR202319" ~ "Elorn",
      seaidsegment == "FR211246" ~ "Rivière d'Auray",
    .default = basin)) |>
  select(basin, seaidsegment)

buildbasins <- bind_rows(
  buildbasinsloire,
  buildbasinsautres) |>
  arrange(basin)

listbasins <- as.list(buildbasins$seaidsegment)  
names(listbasins) <- buildbasins$basin

ui_mont_listbasins <- unlist(listbasins)
save(ui_mont_listbasins, file = file.path(ddatawd, "ui_mont_listbasins.Rdata"))