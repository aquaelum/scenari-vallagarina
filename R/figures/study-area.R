# figure study area

library(sf)
library(dplyr)
library(ggplot2)
library(ggrepel)
library(leafem)
library(mapview)


sf_comuni <- read_sf("data/vallagarina-comuni.gpkg")
sf_cap <- read_sf("data/capluoghi.gpkg")
sf_cap2 <- st_transform(sf_cap, st_crs(sf_comuni))


# check ok ----------------------------------------------------------------
# 
# mapview(sf_comuni)
# mapview(sf_cap) |> 
#   addStaticLabels(label = sf_cap$comune)


# plot final --------------------------------------------------------------


gg <- ggplot()+
  geom_sf(data = sf_comuni)+
  geom_sf(data = sf_cap2)+
  # geom_sf_label(data = sf_cap2, aes(label = comune))+
  geom_label_repel(data = sf_cap2,
                  aes(label = comune, geometry = geom),
                  stat = "sf_coordinates",
                  min.segment.length = 0)+
  cowplot::theme_map()

ggsave("fig/study-area.png", gg, width = 6, height = 6, bg = "white")
