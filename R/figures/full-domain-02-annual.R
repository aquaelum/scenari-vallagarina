# figures all trends

library(data.table)
setDTthreads(4)
library(magrittr)
library(ggplot2)
library(fs)
library(forcats)
library(stringr)
library(ggh4x)


path_out <- "/home/climatedata/other-projects/scenari-vallagarina/fig/full-domain-02-annual/"
path_out_pdf <- "/home/climatedata/other-projects/scenari-vallagarina/fig-pdf/full-domain-02-annual/"
path_figdata <- "/home/climatedata/other-projects/scenari-vallagarina/fig-data/full-domain-02-annual/"
dir_create(path_figdata)


# moving average years
movavg_years <- 21

p_ens <- c(0, 0.05, 0.1, 0.25, 0.5, 0.75, 0.9, 0.95, 1)


lbl_main <- "Cambiamenti rispetto al 1981-2010"

lbl_var <- list(
  tasmin = "Temperature minime giornaliere",
  tasmax = "Temperature massime giornaliere",
  tas = "Temperature medie giornaliere",
  pr = "Precipitazione"
)



# bads --------------------------------------------------------------

dat_bads <- readRDS("data/full-domain/bads-02-annual.rds")

# subset to 1971-2099
dat_bads <- dat_bads[between(year, 1971, 2099)]

# anomalies
dat_bads[between(year, 1981, 2010), 
         .(value_ref = mean(value)), 
         .(variable, gcm, institute_rcm, experiment, model)] %>% 
  merge(dat_bads) -> dat_bads
dat_bads[variable != "pr", value_anom := value - value_ref]
dat_bads[variable == "pr", value_anom := (value - value_ref)/value_ref]

setorder(dat_bads, variable, gcm, institute_rcm, experiment, model, year)

# moving average
dat_bads[, 
         value_anom_movavg := zoo::rollmean(value_anom, movavg_years, fill = NA), 
         .(variable, gcm, institute_rcm, experiment, model)]


# plot
# dat_bads[, model_avg := ifelse(str_detect(model, "model1"),
#                                names(alphas[1]),
#                                names(alphas[2])) %>% fct_inorder()]

dat_bads_ens <- dat_bads[!is.na(value_anom_movavg),
                         c(mitmatmisc::calc_pctl(value_anom_movavg, p_ens),
                           ens_mean = mean(value_anom_movavg)),
                         .(variable, year, experiment)]

# plot --------------------------------------------------------------------

# for testing
# i_var <- "tasmin"

for(i_var in unique(dat_bads_ens$variable)){
  
  # all-in-one
  
  fn_out <- path(path_out,
                 str_c(i_var), 
                 ext = "png")
  dir_create(path_dir(fn_out))
  
  fn_out_pdf <- path(path_out_pdf,
                 str_c(i_var), 
                 ext = "pdf")
  dir_create(path_dir(fn_out_pdf))
  
  gg1 <-
    dat_bads_ens[variable == i_var] %>%
    ggplot(aes(year, ens_mean))+
    geom_hline(yintercept = 0, linetype = "dashed")+
    
    geom_ribbon(aes(ymin = p0, ymax = p100),
                alpha = 0.2, linetype = "blank")+
    geom_line()+
    
    # scale_colour_manual("", values = cols, breaks = lbl_data)+
    # scale_fill_manual("p5-p95", values = cols)+
    # scale_linetype_manual("", values = ltys)+
    facet_grid(. ~ experiment)+
    theme_bw(16)+
    theme(legend.title = element_text(hjust = 0, size = rel(0.8)))+
    # xlim(1950, 2100)+
    xlab(NULL)+
    ggtitle(str_c(lbl_var[[i_var]]),
            lbl_main)
  
  
  if(i_var == "pr"){
    gg1 <- gg1+
      ylab(NULL)+
      scale_y_continuous(labels = scales::label_percent())
  } else {
    gg1 <- gg1+
      ylab("°C")
  }
  
  ggsave(fn_out,
         gg1,
         width = 10, height = 4)
  ggsave(fn_out_pdf,
         gg1,
         width = 10, height = 4)
  
  
  # plot data
  
  fwrite(dat_bads_ens[variable == i_var,
                        .(year, scenario_rcp = experiment,
                          range_low = p0, range_high = p100, line_average = ens_mean)],
         path(path_figdata, i_var, ext = "csv"))
  
  
}





