# latex table of coord capoluoghi


library(sf)
library(dplyr)
# library(kbl)
library(kableExtra)

sf_cap <- read_sf("data/capluoghi.gpkg")

tbl_out <- sf_cap |> 
  st_drop_geometry() |> 
  bind_cols(st_coordinates(sf_cap)) |> 
  rename("Capoluogho" = comune,
         "Quota" = elev,
         "Longitudine E" = X,
         "Latitudine N" = Y)

tbl_out |> 
  kbl("latex", booktabs = T, linesep = "") |> 
  # collapse_rows(columns = 1, valign = "top", latex_hline = "major") |> 
  # gsub("\\raggedright\\arraybackslash ", "", ., fixed = T) |> 
  cat(file = "table/capoluoghi.tex")
