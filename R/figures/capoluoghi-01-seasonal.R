# figures all trends

library(data.table)
setDTthreads(4)
library(magrittr)
library(ggplot2)
library(fs)
library(forcats)
library(stringr)
library(ggh4x)
library(ggridges)

path_out <- "/home/climatedata/other-projects/scenari-vallagarina/fig/capoluoghi-01-seasonal/"
path_out_pdf <- "/home/climatedata/other-projects/scenari-vallagarina/fig-pdf/capoluoghi-01-seasonal/"
path_figdata <- "/home/climatedata/other-projects/scenari-vallagarina/fig-data/capoluoghi-01-seasonal/"
dir_create(path_figdata)


# moving average years
# movavg_years <- 21

# p_ens <- c(0, 0.05, 0.1, 0.25, 0.5, 0.75, 0.9, 0.95, 1)


# lbl_main <- "Cambiamenti rispetto al 1981-2010"

lbl_var <- list(
  tasmin = "Temperature minime giornaliere",
  tasmax = "Temperature massime giornaliere",
  tas = "Temperature medie giornaliere",
  pr = "Precipitazione"
)


lbl_season <- list(
  DJF = "Inverno (Dic-Feb)",
  MAM = "Primavera (Mar-Mag)",
  JJA = "Estate (Giu-Ago)",
  SON = "Autunno (Set-Nov)"
)

dat_periods <- data.table(
  period = rep(c("1981-2010", "2041-2070", "2071-2100"), each = 30),
  year = c(1981:2010, 2041:2070, 2071:2100)
)

cols <- setNames(c("black", "#fe9929", "#d95f0e"),
                 c("1981-2010", "2041-2070", "2071-2100"))


# bads --------------------------------------------------------------

dat_bads <- readRDS("data/capoluoghi/bads-01-seasonal.rds")

# remove last year djf (incomplete)
dat_bads <- dat_bads[!(season == "DJF" & year == 2099)]

# subset to periods
dat_bads <- dat_bads |> merge(dat_periods)

dat_bads[, season_it := fct_recode(season, 
                                   "Inverno (Dic-Feb)" = "DJF",
                                   "Primavera (Mar-Mag)" = "MAM",
                                   "Estate (Giu-Ago)" = "JJA",
                                   "Autunno (Set-Nov)" = "SON")]   
# 
# dat_bads_ens <- dat_bads[!is.na(value_anom_movavg),
#                          c(mitmatmisc::calc_pctl(value_anom_movavg, p_ens),
#                            ens_mean = mean(value_anom_movavg)),
#                          .(season, season_it, variable, year, experiment)]


# weird values 
dat_bads <- dat_bads[!(institute_rcm == "MOHC-HadREM3-GA7-05" & year == 2100)]

# plot --------------------------------------------------------------------

# for testing
# i_var <- "tasmin"
# i_seas <- "DJF"
# i_comune <- "Ala"
for(i_var in unique(dat_bads$variable)){
  
  for(i_comune in unique(dat_bads$comune)){
    
    for(i_seas in unique(dat_bads$season)){
      
      fn_out <- path(path_out,
                     str_c(i_comune, i_var, i_seas, sep = "_"), 
                     ext = "png")
      fn_out_pdf <- path(path_out_pdf,
                         str_c(i_comune, i_var, i_seas, sep = "_"), 
                         ext = "pdf")
      
      # dat_plot <- dat_bads[variable == i_var & comune == i_comune & season == i_seas &
      #                        model == "model1"]
      dat_plot <- dat_bads[variable == i_var & comune == i_comune & season == i_seas ]
      
      
      gg1 <-
        dat_plot |>
        ggplot(aes(value, fill = period, colour = period))+
        # geom_density_ridges(aes(y = model), alpha = 0.3)+
        geom_density(alpha = 0.4)+
        # xlim(-10, 10)+
        # geom_freqpoly()+
        facet_wrap(~experiment)+
        scale_fill_manual("Periodo", values = cols, aesthetics = c("fill", "colour"))+
        theme_bw(16)+
        theme(legend.title = element_text(hjust = 0, size = rel(0.8)))+
        ylab("Densità")+
        ggtitle(i_comune,
                str_c(lbl_var[[i_var]], ", ", lbl_season[[i_seas]]))
      
      if(i_var == "pr"){
        gg1 <- gg1+
          xlab("mm")
      } else {
        gg1 <- gg1+
          xlab("°C")
      }
      
      # gg1
      
      
      ggsave(fn_out,
             gg1,
             width = 12, height = 4,
             create.dir = T)
      ggsave(fn_out_pdf,
             gg1,
             width = 12, height = 4,
             create.dir = T)
      
    }
    
    
    
    # all-in-one
    
    
    fn_out <- path(path_out,
                   "combined",
                   str_c(i_comune, "_", i_var),
                   ext = "png")
    fn_out_pdf <- path(path_out_pdf,
                       "combined",
                       str_c(i_comune, "_", i_var),
                       ext = "pdf")
    
    
    # dat_plot <- dat_bads[variable == i_var & comune == i_comune & 
    #                        model == "model1"]
    
    dat_plot <- dat_bads[variable == i_var & comune == i_comune]
    
    gg1 <-
      dat_plot |>
      ggplot(aes(value, fill = period, colour = period))+
      # geom_density_ridges(aes(y = model), alpha = 0.3)+
      geom_density(alpha = 0.4)+
      # xlim(-10, 10)+
      # geom_freqpoly()+
      # facet_wrap(~experiment)+
      facet_grid(experiment ~ season_it, scales = "free")+
      scale_fill_manual("Periodo", values = cols, aesthetics = c("fill", "colour"))+
      theme_bw(16)+
      theme(legend.title = element_text(hjust = 0, size = rel(0.8)))+
      ylab("Probabilità")+
      ggtitle(i_comune,
              str_c(lbl_var[[i_var]], ", ", lbl_season[[i_seas]]))
    
    if(i_var == "pr"){
      gg1 <- gg1+
        xlab("mm")
    } else {
      gg1 <- gg1+
        xlab("°C")
    }
    
    # gg1
    
    
    ggsave(fn_out,
           gg1,
           width = 14, height = 8,
           create.dir = T)
    ggsave(fn_out_pdf,
           gg1,
           width = 14, height = 8,
           create.dir = T)
    
    
    
  }
  
  
}





