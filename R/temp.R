
# capoluoghi pdf for all models? ------------------------------------------

i_var <- "pr"
i_var <- "tasmin"
i_seas <- "DJF"
i_comune <- "Ala"

  gg1 <-
dat_bads[variable == i_var & comune == i_comune & season == i_seas ] |>
  ggplot(aes(value, fill = period, colour = period))+
  # geom_density_ridges(aes(y = model), alpha = 0.3)+
  geom_density(alpha = 0.4)+
  # xlim(-10, 10)+
  # geom_freqpoly()+
  # facet_wrap(~experiment)+
    # facet_grid(experiment ~ model)+
  scale_fill_manual("Periodo", values = cols, aesthetics = c("fill", "colour"))+
  theme_bw()+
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

gg1
 