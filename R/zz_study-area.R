# 

# library(giscoR)
library(sf)
library(dplyr)
library(readr)
# library(terra)
library(stars)

# not enough nuts3
# sf1 <- gisco_get_nuts(country = "Italy", nuts_level = 3)
# sf1 |> plot()
# 
# sf2 <- gisco_get_nuts(nuts_id = "ITH2", nuts_level = 3)
# sf2 |> plot()



# from PAT geo info -------------------------------------------------------



sf1 <- read_sf("data-raw/trentino-comuni/ammcom.gpkg")

sf_names <- sf1$nome |> sort()

communi_vallagarina <- c("Ala", "Avio", "Besenello", "Brentonico",
                         "Calliano", "Isera", "Mori", "Nogaredo",
                         "Nomi", "Pomarolo", "Ronzo-Chienis",
                         "Rovereto", "Terragnolo", "Trambileno",
                         "Vallarsa", "Villa Lagarina", "Volano")
to_subset <- stringr::str_to_upper(communi_vallagarina)

to_subset[to_subset %in% sf_names]
to_subset[! to_subset %in% sf_names]

sf2 <- sf1 |> 
  filter(nome %in% to_subset) |> 
  select(name = nome, area = supcom, elev = altcom) |> 
  arrange(name) |> 
  mutate(name2 = communi_vallagarina)

sf2
write_sf(sf2, "data/vallagarina-comuni.gpkg")


sf3 <- sf2 |> st_union()
write_sf(sf3, "data/vallagarina.gpkg")


sf4 <- sf3 |> st_buffer(1000)
write_sf(sf4, "data/vallagarina-buff1km.gpkg")


# manual wikipedia coords capoluoghi --------------------------------------

source("R/functions/dms_to_decimal.R")
tbl_cl <- read_csv("data-raw/coord-capluoghi.csv")

# v1
# df_lonlat <- dms_to_decimal(tbl_cl$coord)
# tbl_cl2 <- tbl_cl |> 
#   bind_cols(df_lonlat) |> 
#   select(comune, elev, lon = longitude, lat = latitude)
# sf_cl <- st_as_sf(tbl_cl2, coords = c("lon", "lat"), crs = 4326)

# v2
l1 <- tbl_cl$coord2 |> 
  str_split(", ") |> 
  purrr::map(parse_number)
mat_cor <- do.call(rbind, l1)

tbl_cl2 <- tbl_cl |> 
  mutate(lat = mat_cor[, 1], lon = mat_cor[, 2]) |> 
  select(comune, elev, lon, lat)

sf_cl <- st_as_sf(tbl_cl2, coords = c("lon", "lat"), crs = 4326)

write_sf(sf_cl, "data/capluoghi.gpkg")




