#

library(stars)
library(data.table)
setDTthreads(4)
library(magrittr)
library(foreach)
library(fs)
library(purrr)

sf_vg <- sf::read_sf("data/vallagarina.gpkg") |> st_transform(st_crs(4326))
sf_vg_buff1km <- sf::read_sf("data/vallagarina-buff1km.gpkg") |> 
  st_transform(st_crs(4326))



# elev  -------------------------------------------------------------------

rs_elev <- read_stars("/home/climatedata/climate_scenarios_appa/dati_topografia/orog_eudem_1km.nc")
names(rs_elev) <- "elev"

rs_elev_vg <- rs_elev[sf_vg_buff1km]
rs_elev_vg$elev |> as.vector() |> summary()
rs_elev_vg2 <- cut(rs_elev_vg, c(0, 500, 1000, 1500, 2100), dig.lab = 5)

# plot(rs_elev_vg2)

# seasonal ----------------------------------------------------------------


path_in <- "/home/climatedata/climate_scenarios_appa/dati_spaziotemporali/downscaling-1km_stagionale/"

dat_loop <- dir_ls(path_in) %>% 
  map(\(x){
    all_files <- dir_ls(x)
    dat <- data.table(fn = all_files, experiment = path_file(x))
    dat[, c("variable", "model", "institute_rcm", "gcm") := 
          tstrsplit(path_ext_remove(path_file(fn)), "_")]
    dat
  }) %>% rbindlist()

dat_out <- foreach(
  i = 1:nrow(dat_loop),
  .final = rbindlist
) %do% {
  
  rs <- read_stars(dat_loop[i, fn])
  names(rs) <- dat_loop[i, variable]
  # st_crs(rs) <- 4326
  
  
  rs_vg <- rs[sf_vg_buff1km]
  
  dat_i2 <- map(levels(rs_elev_vg2$elev), \(x){
    
    rs_i <- rs_vg[rs_elev_vg2 == x]
    rs_i_mean <- st_apply(rs_i, "time", mean, na.rm = T)
    
    dat_i <- data.table(
      year = st_get_dimension_values(rs_i_mean, "time") %>% lubridate::year(),
      season = st_get_dimension_values(rs_i_mean, "time") %>% month() %>% mitmatmisc::season_fct(),
      value = rs_i_mean[["mean"]] %>% as.vector
    )
    
    cbind(dat_i, elev_fct = x)
  }) |> rbindlist()
  
  
  
  cbind(dat_i2, 
        dat_loop[i, -c("fn")])
  
}




saveRDS(dat_out, "data/elev/bads-01-seasonal.rds")






# annual ------------------------------------------------------------------



path_in <- "/home/climatedata/climate_scenarios_appa/dati_spaziotemporali/downscaling-1km_annuale/"

dat_loop <- dir_ls(path_in) %>% 
  map(\(x){
    all_files <- dir_ls(x)
    dat <- data.table(fn = all_files, experiment = path_file(x))
    dat[, c("variable", "model", "institute_rcm", "gcm") := 
          tstrsplit(path_ext_remove(path_file(fn)), "_")]
    dat
  }) %>% rbindlist()

dat_out <- foreach(
  i = 1:nrow(dat_loop),
  .final = rbindlist
) %do% {
  
  rs <- read_stars(dat_loop[i, fn])
  names(rs) <- dat_loop[i, variable]
  # st_crs(rs) <- 4326
  
  rs_vg <- rs[sf_vg_buff1km]
  
  dat_i2 <- map(levels(rs_elev_vg2$elev), \(x){
    
    rs_i <- rs_vg[rs_elev_vg2 == x]
    rs_i_mean <- st_apply(rs_i, "time", mean, na.rm = T)
    
    dat_i <- data.table(
      year = st_get_dimension_values(rs_i_mean, "time") %>% lubridate::year(),
      # season = st_get_dimension_values(rs_i_mean, "time") %>% month() %>% mitmatmisc::season_fct(),
      value = rs_i_mean[["mean"]] %>% as.vector
    )
    
    cbind(dat_i, elev_fct = x)
  }) |> rbindlist()
  
  
  cbind(dat_i2, 
        dat_loop[i, -c("fn")])
  
}




saveRDS(dat_out, "data/elev/bads-02-annual.rds")



# etccdi ------------------------------------------------------------------



path_in <- "/home/climatedata/climate_scenarios_appa/dati_spaziotemporali/downscaling-1km_annuale_indici/"

dat_loop <- dir_ls(path_in) %>% 
  map(\(x){
    dir_ls(x) %>% 
      map(\(y){
        data.table(fn = dir_ls(y), mig = path_file(y))
      }) %>% rbindlist() %>% cbind(experiment = path_file(x))
  }) %>% rbindlist()

dat_loop[, ind := path_file(fn) %>% path_ext_remove()]
dat_loop[, c("model", "institute_rcm", "gcm") := tstrsplit(mig, "_")]
dat_loop[, mig := NULL]

# lapply(all_files, eurocordexr::get_varnames)

dat_out <- foreach(
  i = 1:nrow(dat_loop),
  .final = rbindlist
) %do% {
  
  rs <- read_stars(dat_loop[i, fn])
  if(dat_loop[i, ind] %in% c("CDD", "Rx5day")) rs <- rs[1,,,]
  names(rs) <- dat_loop[i, ind]
  # st_crs(rs) <- 4326
  
  rs_vg <- rs[sf_vg_buff1km]
  
  dat_i2 <- map(levels(rs_elev_vg2$elev), \(x){
    
    rs_i <- rs_vg[rs_elev_vg2 == x]
    rs_i_mean <- st_apply(rs_i, "time", mean, na.rm = T)
    
    dat_i <- data.table(
      year = st_get_dimension_values(rs_i_mean, "time") %>% lubridate::year(),
      # season = st_get_dimension_values(rs_i_mean, "time") %>% month() %>% mitmatmisc::season_fct(),
      value = rs_i_mean[["mean"]] %>% as.vector
    )
    
    cbind(dat_i, elev_fct = x)
  }) |> rbindlist()
  
  cbind(dat_i2, 
        dat_loop[i, -c("fn")])
  
}


saveRDS(dat_out, "data/elev/bads-03-etccdi.rds")
