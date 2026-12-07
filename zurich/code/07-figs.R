# Filename: 07-figs.R 
#
# Figures for Chapter 7 of vis4sds 
# 
# Author: Roger Beecham
#
#
#-----------------------------------------
# Contents
#-----------------------------------------
# 
# 1. Packages and data
# 2. Concepts graphics
# 3. Techniques graphics
#-----------------------------------------


#-----------------------------------------
# 1. Packages and Data
#-----------------------------------------

# 1.1 Packages ---------------------------

library(tidyverse)
library(tidymodels) # For bootstrapping
library(here)
library(sf)
library(lubridate)
library(gganimate)
#install.packages("ggdist")
library(ggdist)
#install.packages("distributional")
library(distributional)
library(patchwork)

source(here("zurich", "code", "book_theme.R"))

# 1.2 Data ---------------------------
ped_veh <- fst::read_fst(here("../", "data", "ch4", "ped_veh.fst"))


#-----------------------------------------
# 2. Concepts graphics
#-----------------------------------------

# 2.3 Ensemble plot  -----------------------

rate_boots_selected <- ped_veh |> 
  mutate(
    is_ksi=accident_severity!="Slight",
    year=lubridate::year(date)
  ) |> 
  filter(year==2019,
         local_authority_district %in% c("Bristol, City of", "Sheffield", "Bromsgrove", "Cotswold")
  ) %>%
  select(local_authority_district, is_ksi) |> 
  nest(data=-local_authority_district) |> 
  mutate(la_boot=map(data, bootstraps, times=1000, apparent=TRUE)) |> 
  select(-data) |> 
  unnest(la_boot) |> 
  mutate(
    is_ksi=map(splits, ~ analysis(.) |>  pull(is_ksi)),
    ksi_rate=map_dbl(is_ksi, ~mean(.x)),
    sample_size=map_dbl(is_ksi, ~length(.x))
  ) |> 
  select(-c(splits, is_ksi))


plot <- rate_boots_selected %>%
  group_by(local_authority_district) %>%
  mutate(std.error=sd(ksi_rate)/sqrt(sample_size), lower=quantile(ksi_rate,probs=.025), upper=quantile(ksi_rate,probs=.975)) %>%
  filter(id=="Apparent") %>%
  ggplot(
    aes(x=reorder(local_authority_district, ksi_rate),
        y=ksi_rate,ymin=lower, ymax=upper)) +
  geom_pointrange(colour=site_colours$primary) +
  labs(y="estimated ksi rate", x="local authority") +
  coord_flip()

ggsave(filename=here("figs", "07", "bootstrap_selected.png"), plot=plot,width=5.5, height=3, dpi=300)

plot <- rate_boots_selected %>%
  group_by(local_authority_district) %>%
  mutate(std.error=sd(ksi_rate)/sqrt(sample_size), lower=quantile(ksi_rate,probs=.025), upper=quantile(ksi_rate,probs=.975)) %>%
  filter(id=="Apparent") %>%
  ggplot(
    aes(x=reorder(local_authority_district, ksi_rate),
        y=ksi_rate)) +
  geom_point(colour=site_colours$primary) +
  geom_richtext(data = . %>% filter(!local_authority_district %in% c("Cotswold", "Sheffield")), 
                aes(y=ksi_rate+0.02, label=paste0(round(ksi_rate*100,0),"% ksi<br> #", sample_size, " crashes")), hjust="left",vjust="middle", label.colour = NA, size=3,
                colour="#525252", fill="transparent") +
  geom_richtext(data = . %>% filter(local_authority_district %in% c("Cotswold", "Sheffield")), 
                aes(y=ksi_rate-0.02, label=paste0(round(ksi_rate*100,0),"% ksi<br> #", sample_size, " crashes")), hjust="right",vjust="middle", label.colour = NA, size=3,
                colour="#525252", fill="transparent") +
  labs(y="estimated ksi rate", x="local authority") +
  coord_flip()

ggsave(filename=here("figs", "07", "cars_crime_1.png"), plot=plot,width=5.5, height=3, dpi=300)

plot <- rate_boots_selected %>%
  group_by(local_authority_district) %>%
  mutate(std.error=sd(ksi_rate)/sqrt(sample_size), lower=quantile(ksi_rate,probs=.025), upper=quantile(ksi_rate,probs=.975)) %>%
  filter(id=="Apparent") %>%
  ggplot(
    aes(x=reorder(local_authority_district, ksi_rate),
        y=ksi_rate)) +
  geom_point(colour=site_colours$primary) +
  geom_richtext(data = . %>% filter(local_authority_district == "Cotswold"), 
                aes(y=ksi_rate-0.02, label=paste0(round(ksi_rate*100,0),"% ksi<br>**#19 crashes**")), hjust="right",vjust="middle", label.colour = NA, size=3,
                colour="#525252", fill="transparent") +
  geom_richtext(data = . %>% filter(local_authority_district == "Sheffield"), 
                aes(y=ksi_rate-0.02, label=paste0(round(ksi_rate*100,0),"% ksi<br>#248 crashes")), hjust="right",vjust="middle", label.colour = NA, size=3,
                colour="#525252", fill="transparent") +
  geom_richtext(data = . %>% filter(local_authority_district == "Bristol, City of"), 
                aes(y=ksi_rate+0.02, label=paste0(round(ksi_rate*100,0),"% ksi<br> #", sample_size, " crashes")), hjust="left",vjust="middle", label.colour = NA, size=3,
                colour="#525252", fill="transparent") +
  geom_richtext(data = . %>% filter(local_authority_district == "Bromsgrove"), 
                aes(y=ksi_rate+0.02, label=paste0(round(ksi_rate*100,0),"% ksi<br> **#27 crashes**")), hjust="left",vjust="middle", label.colour = NA, size=3,
                colour="#525252", fill="transparent") +
  labs(y="estimated ksi rate", x="local authority") +
  coord_flip()

ggsave(filename=here("figs", "07", "cars_crime_2.png"), plot=plot,width=5.5, height=3, dpi=300)

# 2.4 Distributional plot  -----------------------

half_eye <- rate_boots_selected %>%
  group_by(local_authority_district) %>%
  mutate(std.error=sd(ksi_rate), lower=quantile(ksi_rate,probs=.025), upper=quantile(ksi_rate,probs=.975)) %>%
  filter(id=="Apparent") %>%
  ggplot(aes(x=reorder(local_authority_district, ksi_rate), y=ksi_rate)) +
  stat_slabinterval(
    aes(dist = dist_normal(mu = ksi_rate, sigma = std.error)),
    point_size = 1.5, 
    # point_size=0, stroke=0, interval_alpha=0, size=0, slab_alpha=0,
    colour=site_colours$primary, fill=site_colours$primary, alpha=.5
    ) +
  labs(y="estimated ksi rate", x="local authority")+ #, subtitle="Half-eyes")+
  coord_flip()


dot1 <- rate_boots_selected %>%
  group_by(local_authority_district) %>%
  mutate(std.error=sd(ksi_rate), lower=quantile(ksi_rate,probs=.025), upper=quantile(ksi_rate,probs=.975)) %>%
  filter(id=="Apparent") |> 
  mutate(label=paste0("**", round(ksi_rate*1000,0), "** KSI per <br>", "1,000 crashes")) |> 
  ggplot(aes(x=reorder(local_authority_district, ksi_rate), y=ksi_rate)) +
  #geom_richtext(aes(label=label), label.colour = NA) +
  stat_slabinterval(
    aes(dist = dist_normal(mu = ksi_rate, sigma = std.error)),
    point_size = 5, alpha=.8,
    point_size=0, stroke=0, interval_alpha=0, size=0, slab_alpha=0
  ) +
  
  labs(y="estimated ksi rate", x="local authority")+ #, subtitle="Half-eyes")+
  coord_flip() +
  theme(axis.text.x=element_blank())


dot2 <- rate_boots_selected %>%
  group_by(local_authority_district) %>%
  mutate(std.error=sd(ksi_rate), lower=quantile(ksi_rate,probs=.025), upper=quantile(ksi_rate,probs=.975)) %>%
  filter(id=="Apparent") |> 
  mutate(label=paste0(round(ksi_rate*1000,0))) |> 
  ggplot(aes(x=reorder(local_authority_district, ksi_rate), y=ksi_rate)) +
  geom_richtext(aes(label=label), label.colour = NA, nudge_x = .25, family="Avenir") +
  stat_slabinterval(
    aes(dist = dist_normal(mu = ksi_rate, sigma = std.error)),
    point_size = 5, alpha=.8,
    point_size=0, stroke=0, interval_alpha=0, size=0, slab_alpha=0
  ) +
  
  labs(y="estimated ksi per 1k crashes", x="local authority")+ #, subtitle="Half-eyes")+
  coord_flip() +
  theme(axis.text.x=element_blank())


dot3 <- rate_boots_selected %>%
  group_by(local_authority_district) %>%
  mutate(std.error=sd(ksi_rate), lower=quantile(ksi_rate,probs=.025), upper=quantile(ksi_rate,probs=.975)) %>%
  filter(id=="Apparent") |> 
  mutate(label=paste0("**", round(ksi_rate*1000,0), "** KSI per <br>", "1,000 crashes")) |> 
  ggplot(aes(x=reorder(local_authority_district, ksi_rate), y=ksi_rate)) +
  #geom_richtext(aes(label=label), label.colour = NA) +
  stat_slabinterval(
    aes(dist = dist_normal(mu = ksi_rate, sigma = std.error)),
    point_size = 3,
     stroke=1, size=3, slab_alpha=0, alpha=.8
  ) +
  
  labs(y="estimated ksi per 1k crashes", x="local authority")+ #, subtitle="Half-eyes")+
  coord_flip() +
  theme(axis.text.x=element_blank())



dot4 <- rate_boots_selected %>%
  group_by(local_authority_district) %>%
  mutate(std.error=sd(ksi_rate), lower=quantile(ksi_rate,probs=.025), upper=quantile(ksi_rate,probs=.975)) %>%
  filter(id=="Apparent") |> 
  mutate(label=paste0("**", round(ksi_rate*1000,0), "** KSI per <br>", "1,000 crashes")) |> 
  ggplot(aes(x=reorder(local_authority_district, ksi_rate), y=ksi_rate)) +
  #geom_richtext(aes(label=label), label.colour = NA) +
  stat_slabinterval(
    aes(dist = dist_normal(mu = ksi_rate, sigma = std.error)),
    point_size = 3,
    stroke=1, size=3, slab_alpha=0.8, alpha=.8
  ) +
  
  labs(y="estimated ksi per 1k crashes", x="local authority")+ #, subtitle="Half-eyes")+
  coord_flip() +
  theme(axis.text.x=element_blank())

dot5 <- rate_boots_selected %>%
  group_by(local_authority_district) %>%
  mutate(std.error=sd(ksi_rate), lower=quantile(ksi_rate,probs=.025), upper=quantile(ksi_rate,probs=.975)) %>%
  filter(id=="Apparent") |> 
  mutate(label=paste0("**", round(ksi_rate*1000,0), "** KSI per <br>", "1,000 crashes")) |> 
  ggplot(aes(x=reorder(local_authority_district, ksi_rate), y=ksi_rate)) +
  #geom_richtext(aes(label=label), label.colour = NA) +
  stat_gradientinterval(aes(ydist=dist_normal(mu=ksi_rate, sigma=std.error)),
    stroke=1, size=3, alpha=.8, point_size=3
   ) +
  
  labs(y="estimated ksi per 1k crashes", x="local authority")+ #, subtitle="Half-eyes")+
  coord_flip() +
  theme(axis.text.x=element_blank())

dot6 <- rate_boots_selected %>%
  group_by(local_authority_district) %>%
  mutate(std.error=sd(ksi_rate), lower=quantile(ksi_rate,probs=.025), upper=quantile(ksi_rate,probs=.975)) %>%
  filter(id=="Apparent") |> 
  mutate(label=paste0("**", round(ksi_rate*1000,0), "** KSI per <br>", "1,000 crashes")) |> 
  ggplot(aes(x=reorder(local_authority_district, ksi_rate), y=ksi_rate)) +
  #geom_richtext(aes(label=label), label.colour = NA) +
  stat_gradientinterval(aes(ydist=dist_normal(mu=ksi_rate, sigma=std.error)),
                        stroke=0, size=0, interval_alpha=0, point_size=0, 
  ) +
  
  labs(y="estimated ksi per 1k crashes", x="local authority")+ #, subtitle="Half-eyes")+
  coord_flip() +
  theme(axis.text.x=element_blank())


ggsave(filename=here("figs", "07", "dot6.png"), plot=dot6,width=5, height=3)



gradient <- rate_boots_selected %>%
  group_by(local_authority_district) %>%
  mutate(
    lower = quantile(ksi_rate, probs = .025),
    upper = quantile(ksi_rate, probs = .975),
    std.error = (upper - lower) / 2
  ) %>%
  filter(id == "Apparent") %>%
  ggplot(aes(y = reorder(local_authority_district, ksi_rate), x = ksi_rate)) +
  stat_dist_gradientinterval(
    aes(dist = dist_normal(mu = ksi_rate, sigma = std.error)),
    orientation = "horizontal",
     point_colour = NA,
    interval_colour = NA, colour = site_colours$primary, fill = site_colours$primary, alpha = .7
  ) +
  labs(x = "estimated ksi rate", y = "local authority") +
  coord_cartesian(xlim = c(0, NA)) +
  theme(
    #axis.text.y=element_blank(),
    #axis.title.y=element_blank()
  )

ggsave(filename=here("figs", "07", "cars_crime_3.png"), plot=gradient,width=5.5, height=3, dpi=300)

gradient <- rate_boots_selected %>%
  group_by(local_authority_district) %>%
  mutate(
    lower = quantile(ksi_rate, probs = .025),
    upper = quantile(ksi_rate, probs = .975),
    std.error = (upper - lower) / 2
  ) %>%
  filter(id == "Apparent") %>%
  ggplot(aes(y = reorder(local_authority_district, ksi_rate), x = ksi_rate)) +
  stat_dist_gradientinterval(
    aes(dist = dist_normal(mu = ksi_rate, sigma = std.error)),
    orientation = "horizontal",
    point_colour = NA,
    interval_colour = NA, colour = site_colours$primary, fill = site_colours$primary, alpha = .7
  ) +
  labs(x = "estimated ksi rate", y = "local authority") +
  annotate("curve", x=.5, xend=.2, y=1, yend=1, linewidth=.2, colour="#525252", arrow = arrow(length = unit(0.01, "npc")), curvature = -0.2) +
  annotate("richtext", x=.53,y=1, hjust="left",vjust="middle",  size=3.5, colour="#525252", label.colour = NA, fill="transparent", lineheight=1.05,
           label="*aleatory* vs. *epistemic*<br>uncertainty") +
  coord_cartesian(xlim = c(0, NA)) +
  theme(
    #axis.text.y=element_blank(),
    #axis.title.y=element_blank()
  )

ggsave(filename=here("figs", "07", "cars_crime_4.png"), plot=gradient,width=5.5, height=3, dpi=300)

plot <- half_eye + gradient + plot_layout(nrow=1)

ggsave(filename=here("figs", "07", "selected_uncertainty.png"), plot=plot,width=8, height=3, dpi=300)
