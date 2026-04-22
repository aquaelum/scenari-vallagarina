#

library(sf)
library(terra)
library(ggplot2)
library(dplyr)

sf1 <- read_sf("data/vallagarina.gpkg")

# rs1 <- rast("/home/climatedata/obs/orography/crespi_lonlat_1km_temperature.nc")
rs1 <- rast("/home/climatedata/obs/orography/crespi_1km_temperature.tif")
rs2 <- project(rs1, sf1)

tbl1 <- extract(rs2, sf1, xy = T) |> as_tibble()

tbl2 <- sf1 |> 
  st_drop_geometry() |> 
  mutate(ID = 1:17) |> 
  rename(elev2 = elev) |> 
  right_join(tbl1) |> 
  rename(elev = crespi_1km_temperature)

tbl2 |> 
  group_by(name2) |> 
  summarise(elev = mean(elev), elev2 = unique(elev2))

tbl2 |> 
  ggplot(aes(x, y, fill = elev))+
  geom_raster()+
  # facet_wrap(~name2, scales = "free")+
  scale_fill_viridis_c()+
  theme_bw()

tbl2 |> 
  ggplot(aes(elev))+
  geom_histogram(binwidth = 100)+
  theme_bw()+
  ggtitle("Elevation distribution for Vallagarina",
          "from the 1km grid (-> downscaled climate data)")

ggsave("fig/elev-dist-1-full-area.png", width = 6, height = 4)


tbl2 |> 
  ggplot(aes(elev))+
  geom_histogram(binwidth = 100)+
  facet_wrap(~name2)+
  theme_bw()+
  ggtitle("Elevation distribution for Vallagarina",
          "from the 1km grid (-> downscaled climate data)")

ggsave("fig/elev-dist-2-by-comune.png", width = 12, height = 6)