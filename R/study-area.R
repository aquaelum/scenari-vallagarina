# 

# library(giscoR)
library(sf)
library(dplyr)


# not enough nuts3
# sf1 <- gisco_get_nuts(country = "Italy", nuts_level = 3)
# sf1 |> plot()
# 
# sf2 <- gisco_get_nuts(nuts_id = "ITH2", nuts_level = 3)
# sf2 |> plot()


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

write_sf(sf2, "data/vallagarina.gpkg")
