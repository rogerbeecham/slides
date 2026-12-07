# Filename: ksi-sequence.R
#
# Build-up sequence of KSI-rate plots for four selected LAs (adapted from 07-figs.R)
#
# Author: Roger Beecham
#
#
#-----------------------------------------
# Contents
#-----------------------------------------
#
# 1. Packages and data
# 2. Build-up sequence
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
library(ggdist)
library(distributional)
library(ggtext) # For geom_richtext

source(here("zurich", "code", "book_theme.R"))

site_colours <- list(primary="#003b8e")

# 1.2 Data ---------------------------
ped_veh <- fst::read_fst(here("../", "data", "ch4", "ped_veh.fst"))


#-----------------------------------------
# 2. Build-up sequence
#-----------------------------------------

# 2.1 Bootstrap  -----------------------

set.seed(1234)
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

# Point estimates, SEs and 95% CIs
rate_estimates <- rate_boots_selected %>%
  group_by(local_authority_district) %>%
  mutate(std.error=sd(ksi_rate), lower=quantile(ksi_rate,probs=.025), upper=quantile(ksi_rate,probs=.975)) %>%
  filter(id=="Apparent") |>
  ungroup()

# Shared scales so that each plot in the sequence aligns exactly
# (limits set via coord_* so values beyond 0-100% are clipped, not dropped)
ksi_scale <- scale_y_continuous(labels=scales::label_percent(), breaks=seq(0,1,.25))
ksi_labs <- labs(y="estimated KSI rate", x="local authority")
# Horizontal equivalents for the ggdist plots
ksi_scale_h <- scale_x_continuous(labels=scales::label_percent(), breaks=seq(0,1,.25))
ksi_labs_h <- labs(x="estimated KSI rate", y="local authority")


# 2.2 Axes only  -----------------------

plot <- rate_estimates %>%
  ggplot(
    aes(x=reorder(local_authority_district, ksi_rate),
        y=ksi_rate)) +
  geom_point(alpha=0) +
  ksi_scale + ksi_labs +
  coord_flip(ylim=c(0,1))

ggsave(filename=here("zurich", "img", "ksi_seq_1.png"), plot=plot,width=5.5, height=3, dpi=300)


# 2.3 Dots  -----------------------

plot <- rate_estimates %>%
  ggplot(
    aes(x=reorder(local_authority_district, ksi_rate),
        y=ksi_rate)) +
  geom_point(colour=site_colours$primary, size=2.5) +
  ksi_scale + ksi_labs +
  coord_flip(ylim=c(0,1))

ggsave(filename=here("zurich", "img", "ksi_seq_2.png"), plot=plot,width=5.5, height=3, dpi=300)


# 2.4 Dots + KSI rate  -----------------------

plot <- rate_estimates %>%
  ggplot(
    aes(x=reorder(local_authority_district, ksi_rate),
        y=ksi_rate)) +
  geom_point(colour=site_colours$primary, size=2.5) +
  geom_richtext(aes(y=ksi_rate+0.02, label=paste0("<span style='font-family:\"Avenir Heavy\"'>", round(ksi_rate*100,0), "% KSI</span><br><span style='color:#FFFFFF'>", sample_size, " crashes</span>")),  # crash count drawn in white so the % sits exactly where it will in the next step
                hjust="left", vjust="middle", label.colour = NA, size=3, lineheight=1.1, family="Avenir Book",
                colour="#525252", fill="transparent") +
  ksi_scale + ksi_labs +
  coord_flip(ylim=c(0,1))

ggsave(filename=here("zurich", "img", "ksi_seq_3.png"), plot=plot,width=5.5, height=3, dpi=300)


# 2.5 Dots + sample size  -----------------------

plot <- rate_estimates %>%
  ggplot(
    aes(x=reorder(local_authority_district, ksi_rate),
        y=ksi_rate)) +
  geom_point(colour=site_colours$primary, size=2.5) +
  geom_richtext(aes(y=ksi_rate+0.02, label=paste0("<span style='font-family:\"Avenir Heavy\"'>", round(ksi_rate*100,0), "% KSI</span><br>", sample_size, " crashes")),
                hjust="left", vjust="middle", label.colour = NA, size=3, lineheight=1.1, family="Avenir Book",
                colour="#525252", fill="transparent") +
  ksi_scale + ksi_labs +
  coord_flip(ylim=c(0,1))

ggsave(filename=here("zurich", "img", "ksi_seq_4.png"), plot=plot,width=5.5, height=3, dpi=300)


# 2.6 Dots + error bars (as bootstrap_selected) -----------------------

plot <- rate_estimates %>%
  ggplot(
    aes(x=reorder(local_authority_district, ksi_rate),
        y=ksi_rate,ymin=lower, ymax=upper)) +
  geom_pointrange(colour=site_colours$primary) +
  ksi_scale + ksi_labs +
  coord_flip(ylim=c(0,1))

ggsave(filename=here("zurich", "img", "ksi_seq_5.png"), plot=plot,width=5.5, height=3, dpi=300)


# 2.7 ggdist point + interval bars only  -----------------------

plot <- rate_estimates %>%
  ggplot(aes(y=reorder(local_authority_district, ksi_rate), x=ksi_rate)) +
  stat_pointinterval(
    aes(dist = dist_normal(mu = ksi_rate, sigma = std.error)),
    orientation="horizontal",
    .width=c(.66, .95), point_size=2.5,
    colour=site_colours$primary
  ) +
  ksi_scale_h + ksi_labs_h +
  coord_cartesian(xlim=c(0,1))

ggsave(filename=here("zurich", "img", "ksi_seq_6.png"), plot=plot,width=5.5, height=3, dpi=300)


# 2.8 ggdist gradient  -----------------------

plot <- rate_estimates %>%
  ggplot(aes(y=reorder(local_authority_district, ksi_rate), x=ksi_rate)) +
  stat_gradientinterval(
    aes(dist = dist_normal(mu = ksi_rate, sigma = std.error)),
    orientation="horizontal",
    point_colour=NA, interval_colour=NA,
    colour=site_colours$primary, fill=site_colours$primary, alpha=.7
  ) +
  ksi_scale_h + ksi_labs_h +
  coord_cartesian(xlim=c(0,1))

ggsave(filename=here("zurich", "img", "ksi_seq_7.png"), plot=plot,width=5.5, height=3, dpi=300)
