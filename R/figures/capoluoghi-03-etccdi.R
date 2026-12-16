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
library(ggridges)

path_out <- "/home/climatedata/other-projects/scenari-vallagarina/fig/capoluoghi-03-extremes/"
path_out_pdf <- "/home/climatedata/other-projects/scenari-vallagarina/fig-pdf/capoluoghi-03-extremes/"
path_figdata <- "/home/climatedata/other-projects/scenari-vallagarina/fig-data/capoluoghi-03-extremes/"
dir_create(path_figdata)

dir_create(path(path_figdata, c("abs", "anom-abs", "anom-rel")))


lbl_main <- "Cambiamenti"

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

dat_ind_info[ind %in% c("R95p", "R99p", "R95pTOT", "R99pTOT"),
             lbl_long_it := str_replace(lbl_long_it, ", ", ",\n")]


dat_periods <- data.table(
  period = rep(c("1981-2010", "2041-2070", "2071-2100"), each = 30),
  year = c(1981:2010, 2041:2070, 2071:2100)
)

cols <- setNames(c("black", "#fe9929", "#d95f0e"),
                 c("1981-2010", "2041-2070", "2071-2100"))


# bads --------------------------------------------------------------

dat_bads <- readRDS("data/capoluoghi/bads-03-etccdi.rds")

stopifnot(all(dat_bads$ind %in% indices_all))


# subset to periods
dat_bads <- dat_bads |> merge(dat_periods)

# anomalies
dat_bads[between(year, 1981, 2010),
         .(value_ref = mean(value)),
         .(ind, experiment, model)] %>%
  merge(dat_bads) -> dat_bads
dat_bads[, value_anom_abs := value - value_ref]
dat_bads[, value_anom_rel := (value - value_ref)/value_ref]

indices_rel <- c("coolDD", "heatDD", indices_pr, indices_other)

indices_sub <- indices_all[indices_all %in% dat_bads$ind]
indices_rel_sub <- indices_rel[indices_rel %in% dat_bads$ind]

# weird values 
dat_bads <- dat_bads[!(institute_rcm == "MOHC-HadREM3-GA7-05" & year == 2100)]

# plot abs --------------------------------------------------------------------

# for testing
# i_ind <- "R95p"
# i_comune <- "Ala"

# i_ind <- "TR"
# i_comune <- "Ronzo-Chienis"
# i_comune <- "Brentonico"

for(i_ind in indices_sub){
  
  for(i_comune in unique(dat_bads$comune)){
    
    fn_out <- path(path_out,
                   # "abs",
                   str_c(i_comune, "_", i_ind), 
                   ext = "png")
    fn_out_pdf <- path(path_out_pdf,
                       # "abs",
                       str_c(i_comune, "_", i_ind), 
                       ext = "pdf")
    
    
    # dat_plot <- dat_bads[ind == i_ind & comune == i_comune &
    #                        model == "model1"]
    dat_plot <- dat_bads[ind == i_ind & comune == i_comune]
    

    gg1 <-
    dat_plot |>
      ggplot(aes(value, fill = period, colour = period))+
      geom_density(alpha = 0.4)+
      facet_wrap(~experiment, scales = "free_y")+
      scale_fill_manual("Periodo", values = cols, aesthetics = c("fill", "colour"))+
      theme_bw(16)+
      theme(legend.title = element_text(hjust = 0, size = rel(0.8)))+
      ylab("Densità")+
      xlab(dat_ind_info[ind == i_ind, ylab])+
      ggtitle(i_comune,
              str_c(dat_ind_info[ind == i_ind, lbl_it], " (", i_ind, "):\n", 
                    dat_ind_info[ind == i_ind, lbl_long_it]))
    
    if(i_ind == "TR"){
      maxd <- dat_plot[, max(density(value)$y), .(period, experiment)][, max(V1)] 
      ymax <- min(maxd, 0.2)   # cap at 0.2 only if it exceeds 0.2
      
      gg1 <- gg1 + 
        scale_y_continuous(limits = c(0, ymax), oob = scales::oob_squish)
    }
    
    ggsave(fn_out,
           gg1,
           width = 12, height = 4.5,
           create.dir = TRUE)
    ggsave(fn_out_pdf,
           gg1,
           width = 12, height = 4.5,
           create.dir = TRUE)
    
  }
  
}




