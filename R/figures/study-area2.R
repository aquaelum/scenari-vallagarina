# figure study area

library(sf)
library(dplyr)
library(ggplot2)
library(ggrepel)
library(leafem)
library(mapview)
library(patchwork)
library(stars)
library(scico)

sf_tn <- readRDS("data/tn-latlon.rds")
sf_comuni <- read_sf("data/vallagarina-comuni.gpkg")
sf_cap <- read_sf("data/capluoghi.gpkg")
sf_cap2 <- st_transform(sf_cap, st_crs(sf_comuni))

rs1 <- read_stars("/home/climatedata/obs/orography/crespi_1km_temperature.tif")
rs2 <- st_warp(rs1, crs = st_crs(sf_comuni))
rs3 <- st_crop(rs2, sf_comuni)

# check ok ----------------------------------------------------------------
# 
# mapview(sf_comuni)
# mapview(sf_cap) |> 
#   addStaticLabels(label = sf_cap$comune)


# plot final --------------------------------------------------------------


gg1 <-
ggplot()+
  geom_sf(data = sf_tn, fill = "grey95")+
  geom_sf(data = sf_comuni, fill = "grey")+
  coord_sf()+
  cowplot::theme_map()

gg3 <- ggplot()+
  geom_stars(data = rs3)+
  scale_fill_scico("Quota [m]", palette = "bukavu", midpoint = 0, na.value = "white")+
  coord_sf()+
  cowplot::theme_map()


gg2 <- ggplot()+
  geom_sf(data = sf_comuni)+
  geom_sf(data = sf_cap2)+
  # geom_sf_label(data = sf_cap2, aes(label = comune))+
  geom_label_repel(data = sf_cap2,
                  aes(label = comune, geometry = geom),
                  stat = "sf_coordinates",
                  min.segment.length = 0)+
  coord_sf()+
  cowplot::theme_map()


gg <- (gg1 + gg2 + gg3)+
  plot_annotation(tag_levels = "a", tag_suffix = ")")

ggsave("fig/study-area3.png", gg, width = 16, height = 6, bg = "white")
