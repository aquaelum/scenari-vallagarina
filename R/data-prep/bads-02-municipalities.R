#

library(stars)
library(data.table)
setDTthreads(4)
library(magrittr)
library(foreach)
library(fs)
library(purrr)

sf_vg <- sf::read_sf("data/vallagarina-comuni.gpkg") |> st_transform(st_crs(4326))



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
  
  
  dat_i2 <- map(1:nrow(sf_vg), \(i_sf){
    
    rs_vg <- rs[sf_vg[i_sf, ]]
    rs_vg_mean <- st_apply(rs_vg, "time", mean, na.rm = T)
    
    dat_i <- data.table(
      year = st_get_dimension_values(rs_vg_mean, "time") %>% lubridate::year(),
      season = st_get_dimension_values(rs_vg_mean, "time") %>% month() %>% mitmatmisc::season_fct(),
      value = rs_vg_mean[["mean"]] %>% as.vector
    )
    dat_i |> cbind(name2 = sf_vg$name2[i_sf])
  }) |> rbindlist()
  
  
  
  cbind(dat_i2, 
        dat_loop[i, -c("fn")])
  
}




saveRDS(dat_out, "data/municipalities/bads-01-seasonal.rds")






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
  
  
  dat_i2 <- map(1:nrow(sf_vg), \(i_sf){
    
    rs_vg <- rs[sf_vg[i_sf, ]]
    rs_vg_mean <- st_apply(rs_vg, "time", mean, na.rm = T)
    
    dat_i <- data.table(
      year = st_get_dimension_values(rs_vg_mean, "time") %>% lubridate::year(),
      #season = st_get_dimension_values(rs_vg_mean, "time") %>% month() %>% mitmatmisc::season_fct(),
      value = rs_vg_mean[["mean"]] %>% as.vector
    )
    dat_i |> cbind(name2 = sf_vg$name2[i_sf])
  }) |> rbindlist()
  
  cbind(dat_i2, 
        dat_loop[i, -c("fn")])
  
}




saveRDS(dat_out, "data/municipalities/bads-02-annual.rds")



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
  
  dat_i2 <- map(1:nrow(sf_vg), \(i_sf){
    
    rs_vg <- rs[sf_vg[i_sf, ]]
    rs_vg_mean <- st_apply(rs_vg, "time", mean, na.rm = T)
    
    dat_i <- data.table(
      year = st_get_dimension_values(rs_vg_mean, "time") %>% lubridate::year(),
      #season = st_get_dimension_values(rs_vg_mean, "time") %>% month() %>% mitmatmisc::season_fct(),
      value = rs_vg_mean[["mean"]] %>% as.vector
    )
    dat_i |> cbind(name2 = sf_vg$name2[i_sf])
  }) |> rbindlist()
  

  
  cbind(dat_i2, 
        dat_loop[i, -c("fn")])
  
}


saveRDS(dat_out, "data/municipalities/bads-03-etccdi.rds")
