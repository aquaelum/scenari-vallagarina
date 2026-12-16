# figures all trends

library(data.table)
setDTthreads(4)
library(magrittr)
library(ggplot2)
library(fs)
library(forcats)
library(stringr)
library(ggh4x)
library(scico)

path_out <- "/home/climatedata/other-projects/scenari-vallagarina/fig/elev-03-extremes/"
path_out_pdf <- "/home/climatedata/other-projects/scenari-vallagarina/fig-pdf/elev-03-extremes/"
path_figdata <- "/home/climatedata/other-projects/scenari-vallagarina/fig-data/elev-03-extremes/"
dir_create(path_figdata)

dir_create(path(path_figdata, c("abs", "anom-abs", "anom-rel")))


# moving average years
movavg_years <- 21

p_ens <- c(0, 0.05, 0.1, 0.25, 0.5, 0.75, 0.9, 0.95, 1)


lbl_main <- "Cambiamenti rispetto al 1981-2010"

indices_pr <- c("CDD", "R10mm", "R20mm",
                "R95p", "R95pTOT", "R99p", "R99pTOT", 
                "RR1", "Rx1day","Rx5day", "SDII")
indices_temp <- c("coolDD", "heatDD", 
                  "FD", "ID", "SU", "SU30", "TR", 
                  str_c(c("Humidex3", "Humidex4", "Humidex5"), "-hourly"))
indices_other <- c("EWS", "HN", "HNd")

indices_all <- c(indices_temp, indices_pr, indices_other)

dat_ind_info <- data.table(ind = indices_all)

dat_ind_info[, ind_unit := "giorni"]
dat_ind_info[ind %in% c("Rx1day","Rx5day", "SDII"), ind_unit := "mm"]
dat_ind_info[ind %in% c("coolDD", "heatDD"), ind_unit := "gradi giorno"]
dat_ind_info[ind %in% c("EWS"), ind_unit := "m/s"]
dat_ind_info[ind %in% c("HN"), ind_unit := "cm"]
dat_ind_info[ind %in% c("R95pTOT", "R99pTOT"), ind_unit := "frazione"]
dat_ind_info[ind %in% str_c(c("Humidex3", "Humidex4", "Humidex5"), "-hourly"), ind_unit := "ore"]
dat_ind_info[, ylab := str_c(ind, " [", ind_unit, "]")]

dat_ind_info_ext <- fread("data-raw/labels_indices.csv", header = F)
setnames(dat_ind_info_ext, c("ind", "lbl_eng", "lbl_it", "lbl_long_it"))

dat_ind_info <- merge(dat_ind_info, dat_ind_info_ext)

# multilines for long labels (increased fontsize)
dat_ind_info[str_detect(lbl_long_it, ", calcolato"), 
             lbl_long_it := str_replace(lbl_long_it, ", calcolato", ",\ncalcolato")]

# bads --------------------------------------------------------------

dat_bads <- readRDS("data/elev/bads-03-etccdi.rds")

stopifnot(all(dat_bads$ind %in% indices_all))

# subset to 1971-2099
dat_bads <- dat_bads[between(year, 1971, 2099)]

# anomalies
dat_bads[between(year, 1981, 2010),
         .(value_ref = mean(value)),
         .(ind, experiment, model, elev_fct)] %>%
  merge(dat_bads) -> dat_bads
dat_bads[, value_anom_abs := value - value_ref]
dat_bads[, value_anom_rel := (value - value_ref)/value_ref]

setorder(dat_bads, elev_fct, ind, experiment, model, year)

# moving average
dat_bads[,
         value_anom_abs_movavg := zoo::rollmean(value_anom_abs, movavg_years, fill = NA),
         .(ind, experiment, model, elev_fct)]
dat_bads[,
         value_anom_rel_movavg := zoo::rollmean(value_anom_rel, movavg_years, fill = NA),
         .(ind, experiment, model, elev_fct)]
dat_bads[,
         value_abs_movavg := zoo::rollmean(value, movavg_years, fill = NA),
         .(ind, experiment, model, elev_fct)]

dat_bads[, elev_fct := factor(elev_fct, 
                              levels = c("(0,500]", "(500,1000]", "(1000,1500]", "(1500,2100]"),
                              labels = str_c(c("(0,500]", "(500,1000]", "(1000,1500]", "(1500,2100]"),
                                             " m"))]

dat_bads_ens_anom_abs <- dat_bads[!is.na(value_anom_abs_movavg),
                                  c(mitmatmisc::calc_pctl(value_anom_abs_movavg, p_ens),
                                    ens_mean = mean(value_anom_abs_movavg)),
                                  .(ind, year, experiment, elev_fct)]
dat_bads_ens_anom_rel <- dat_bads[!is.na(value_anom_rel_movavg),
                                  c(mitmatmisc::calc_pctl(value_anom_rel_movavg, p_ens),
                                    ens_mean = mean(value_anom_rel_movavg)),
                                  .(ind, year, experiment, elev_fct)]
dat_bads_ens_abs <- dat_bads[!is.na(value_abs_movavg),
                             c(mitmatmisc::calc_pctl(value_abs_movavg, p_ens),
                               ens_mean = mean(value_abs_movavg)),
                             .(ind, year, experiment, elev_fct)]



indices_rel <- c("coolDD", "heatDD", indices_pr, indices_other)

indices_sub <- indices_all[indices_all %in% dat_bads$ind]
indices_rel_sub <- indices_rel[indices_rel %in% dat_bads$ind]

# plot abs --------------------------------------------------------------------

# for testing
# i_ind <- "FD"

for(i_ind in indices_sub){
  
  fn_out <- path(path_out,
                 "abs",
                 str_c(i_ind), 
                 ext = "png")
  fn_out_pdf <- path(path_out_pdf,
                 "abs",
                 str_c(i_ind), 
                 ext = "pdf")
  
  gg1 <-
    dat_bads_ens_abs[ind == i_ind] %>%
    ggplot(aes(year, ens_mean, colour = elev_fct, fill = elev_fct))+
    # geom_hline(yintercept = 0, linetype = "dashed")+
    
    geom_ribbon(aes(ymin = p0, ymax = p100), alpha = 0.2, linetype = "blank")+
    geom_line()+    
    
    scale_fill_scico_d("Fascia di quota",
                       palette = "bamako", aesthetics = c("fill", "colour"), 
                       begin = 0.1, end = 0.7)+
      # scale_colour_manual("", values = cols, breaks = lbl_data)+
    # scale_linetype_manual("", values = ltys)+
    # facet_grid(elev_fct ~ experiment)+
    facet_wrap( ~ experiment)+
    theme_bw(16)+
    theme(legend.title = element_text(hjust = 0, size = rel(0.8)))+
    # xlim(1950, 2100)+
    xlab(NULL)+
    ylab(dat_ind_info[ind == i_ind, ylab])+
    ggtitle(str_c(dat_ind_info[ind == i_ind, lbl_it], " (", i_ind, "),\ncambiamenti assoluti"),
            dat_ind_info[ind == i_ind, lbl_long_it])
  
  
  
  ggsave(fn_out,
         gg1,
         width = 12, height = 5,
         create.dir = TRUE)
  ggsave(fn_out_pdf,
         gg1,
         width = 12, height = 5,
         create.dir = TRUE)
  
  
  
  # plot data
  
  fwrite(dat_bads_ens_abs[ind == i_ind,
                      .(year, scenario_rcp = experiment, elev_fct,
                        range_low = p0, range_high = p100, line_average = ens_mean)],
         path(path_figdata, "abs", i_ind, ext = "csv"))
}



# plot anom-abs --------------------------------------------------------------------

# for testing
# i_ind <- "FD"

for(i_ind in indices_sub){
  
  fn_out <- path(path_out,
                 "anom-abs",
                 str_c(i_ind), 
                 ext = "png")
  fn_out_pdf <- path(path_out_pdf,
                     "anom-abs",
                     str_c(i_ind), 
                     ext = "pdf")
  
  gg1 <-
    dat_bads_ens_anom_abs[ind == i_ind] %>%
    ggplot(aes(year, ens_mean, colour = elev_fct, fill = elev_fct))+
    geom_hline(yintercept = 0, linetype = "dashed")+
    
    geom_ribbon(aes(ymin = p0, ymax = p100), alpha = 0.2, linetype = "blank")+
    geom_line()+    
    
    scale_fill_scico_d("Fascia di quota",
                       palette = "bamako", aesthetics = c("fill", "colour"), 
                       begin = 0.1, end = 0.7)+
    # scale_colour_manual("", values = cols, breaks = lbl_data)+
    # scale_linetype_manual("", values = ltys)+
    # facet_grid(elev_fct ~ experiment)+
    facet_wrap( ~ experiment)+
    theme_bw(16)+
    theme(legend.title = element_text(hjust = 0, size = rel(0.8)))+
    # xlim(1950, 2100)+
    xlab(NULL)+
    ylab(dat_ind_info[ind == i_ind, ylab])+
    ggtitle(str_c(dat_ind_info[ind == i_ind, lbl_it], " (", i_ind, "),\ncambiamenti rispetto al 1981-2010"),
            dat_ind_info[ind == i_ind, lbl_long_it])
  
  
  
  ggsave(fn_out,
         gg1,
         width = 12, height = 5,
         create.dir = TRUE)
  ggsave(fn_out_pdf,
         gg1,
         width = 12, height = 5,
         create.dir = TRUE)
  
  
  
  # plot data
  
  fwrite(dat_bads_ens_anom_abs[ind == i_ind,
                      .(year, scenario_rcp = experiment, elev_fct,
                        range_low = p0, range_high = p100, line_average = ens_mean)],
         path(path_figdata, "anom-abs", i_ind, ext = "csv"))
}


# plot anom-rel -----------------------------------------------------------

# for testing
# i_ind <- "SDII"

for(i_ind in indices_rel_sub){
  
  fn_out <- path(path_out,
                 "anom-rel",
                 str_c(i_ind), 
                 ext = "png")
  fn_out_pdf <- path(path_out_pdf,
                     "anom-rel",
                     str_c(i_ind), 
                     ext = "pdf")
  
  gg1 <-
    dat_bads_ens_anom_rel[ind == i_ind] %>%
    ggplot(aes(year, ens_mean, colour = elev_fct, fill = elev_fct))+
    geom_hline(yintercept = 0, linetype = "dashed")+
    
    geom_ribbon(aes(ymin = p0, ymax = p100), alpha = 0.2, linetype = "blank")+
    geom_line()+    
    
    scale_fill_scico_d("Fascia di quota",
                       palette = "bamako", aesthetics = c("fill", "colour"), 
                       begin = 0.1, end = 0.7)+
    scale_y_continuous(labels = scales::label_percent())+
    facet_wrap( ~ experiment)+
    theme_bw(16)+
    theme(legend.title = element_text(hjust = 0, size = rel(0.8)))+
    # xlim(1950, 2100)+
    xlab(NULL)+
    ylab(dat_ind_info[ind == i_ind, ylab])+
    ggtitle(str_c(dat_ind_info[ind == i_ind, lbl_it], " (", i_ind, "),\ncambiamenti rispetto al 1981-2010"),
            dat_ind_info[ind == i_ind, lbl_long_it])
  
  
  
  ggsave(fn_out,
         gg1,
         width = 12, height = 5,
         create.dir = TRUE)
  ggsave(fn_out_pdf,
         gg1,
         width = 12, height = 5,
         create.dir = TRUE)
  
  
  
  # plot data
  
  fwrite(dat_bads_ens_anom_rel[ind == i_ind,
                      .(year, scenario_rcp = experiment, elev_fct,
                        range_low = p0, range_high = p100, line_average = ens_mean)],
         path(path_figdata, "anom-rel", i_ind, ext = "csv"))
  
}





