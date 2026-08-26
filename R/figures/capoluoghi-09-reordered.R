# reorder capoluoghi figures (and subset to meaningful)

library(data.table)
setDTthreads(4)
library(magrittr)
library(fs)
library(forcats)
library(stringr)

path_out <- "/home/climatedata/other-projects/scenari-vallagarina/fig/capoluoghi-09-reordered/"

path_in_seas <- "/home/climatedata/other-projects/scenari-vallagarina/fig/capoluoghi-01-seasonal/"
path_in_extr <- "/home/climatedata/other-projects/scenari-vallagarina/fig/capoluoghi-03-extremes/"

# plus pdf


# indices_pr <- c("CDD", "R10mm", "R20mm",
#                 "R95p", "R95pTOT", "R99p", "R99pTOT", 
#                 "RR1", "Rx1day","Rx5day", "SDII")
# indices_temp <- c("coolDD", "heatDD", 
#                   "FD", "ID", "SU", "SU30", "TR", 
#                   str_c(c("Humidex3", "Humidex4", "Humidex5"), "-hourly"))
# indices_other <- c("EWS", "HN", "HNd")



# seasonal ----------------------------------------------------------------

fn_all <- dir_ls(path_in_seas) |> 
  str_subset("combined", negate = T) |> 
  path_file()

dat1 <- data.table(fn = fn_all)
dat1[, c("capoluogho", "variable", "season") := tstrsplit(path_ext_remove(fn), "_")]
dat1[, variable_n := as.numeric(factor(variable))]
dat1[, season_n := as.numeric(factor(season, levels = c("DJF", "MAM", "JJA", "SON")))]
dat1[, fn_out := sprintf("%s_%02i_%s_%02i_%s.png",
                         capoluogho, variable_n, variable, season_n, season)]

files_old <- path(path_in_seas, dat1$fn)
files_new <- path(path_out, "png", dat1$capoluogho, "seasonal", dat1$fn_out)
dir_create(path_dir(files_new))
file_copy(files_old, files_new)

files_old <- path(str_replace(path_in_seas, fixed("/fig/"), "/fig-pdf/"), 
                  str_replace(dat1$fn, fixed(".png"), ".pdf"))
files_new <- path(path_out, "pdf", dat1$capoluogho, "seasonal", 
                  str_replace(dat1$fn_out, fixed(".png"), ".pdf"))
dir_create(path_dir(files_new))
file_copy(files_old, files_new)


# r95p & TOT (and r99) -> subtitle smaller

# TR -> reduce to 0.2, 0.3 max y-axis


# extremes ----------------------------------------------------------------

variables_to_remove <- c("CDD", "HN", "HNd", "ID", 
                         "R10mm", "R20mm", "R99p", "R99pTOT",
                         "Rx1day", "Rx5day")

fn_all <- dir_ls(path_in_extr) |> 
  path_file()

dat1 <- data.table(fn = fn_all)
dat1[, c("capoluogho", "variable") := tstrsplit(path_ext_remove(fn), "_")]
dat1 <- dat1[!variable %in% variables_to_remove]
# dat1$variable |> table()

dat1[, variable_n := as.numeric(factor(variable))]
dat1[, fn_out := sprintf("%s_%02i_%s.png",
                         capoluogho, variable_n, variable)]

files_old <- path(path_in_extr, dat1$fn)
files_new <- path(path_out, "png", dat1$capoluogho, "climate-indices", dat1$fn_out)
dir_create(path_dir(files_new))
file_copy(files_old, files_new)

files_old <- path(str_replace(path_in_extr, fixed("/fig/"), "/fig-pdf/"), 
                  str_replace(dat1$fn, fixed(".png"), ".pdf"))
files_new <- path(path_out, "pdf", dat1$capoluogho, "climate-indices", 
                  str_replace(dat1$fn_out, fixed(".png"), ".pdf"))
dir_create(path_dir(files_new))
file_copy(files_old, files_new)



