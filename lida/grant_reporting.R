library(tidyverse)
library(here)
library(ggtext)
source(here("data", "book_theme.R"))

dat <- read_csv(here("data", "lida_grant_reporting2.csv"))
# Leeds Price is the figures quoted

grants <- read_csv(here("data", "lida_grants2.csv"))

grant : 134498 > successful

faculty_levels <- dat |> 
  rename(value=`Leeds Price (£)`) |> 
  filter(
    `Phase Type`=="Live Award", 
    str_detect(Faculty, "Faculty of "),
    Grant %in% (grants |> filter(`Phase Type`=="Live Award") |>  pull(Grant))
  ) |>
  mutate(
    Faculty=str_remove(Faculty, "Faculty of "),
    award_date=parse_date_time(`Research Start`, "dmy"), 
    is_new=if_else(award_date > as.Date("2024-10-01"), "> Nov 24 start", "Pre Nov 24 start")
  ) |> 
  group_by(Faculty) |> 
  summarise(tot=sum(value, na.rm=T))


# Share of £ coI 
dat |> 
  rename(value=`Leeds Price (£)`) |> 
  filter(
    `Phase Type`=="Live Award", 
    str_detect(Faculty, "Faculty of "),
    Grant %in% (grants |> pull(Grant))
  ) |>
  mutate(
    Faculty=str_remove(Faculty, "Faculty of "),
    award_date=parse_date_time(`Research Start`, "dmy"), 
    is_new=if_else(award_date > as.Date("2024-10-01"), "Starts post Nov 24", "Starts pre Nov 24")
  ) |> 
  group_by(Grant, Role) |> 
  summarise(tot=sum(value, na.rm=T)) |> ungroup() |> 
  group_by(Grant) |> 
  mutate(total_val=sum(tot)) |> ungroup() |> 
  filter(Role=="PI") |> 
  mutate(share_pi=tot/total_val) |> 
  summarise(mean(share_pi), min(share_pi), max(share_pi))





plot <- dat |> 
    rename(value=`Leeds Price (£)`) |> 
    filter(
      `Phase Type`=="Live Award", 
      str_detect(Faculty, "Faculty of "),
      Grant %in% (grants |> pull(Grant))
      ) |>
     mutate(
       Faculty=str_remove(Faculty, "Faculty of "),
       award_date=parse_date_time(`Research Start`, "dmy"), 
       is_new=if_else(award_date > as.Date("2024-10-01"), "Starts post Nov 24", "Starts pre Nov 24")
       ) |> 
    group_by(Faculty, is_new, Role) |> 
    summarise(tot=sum(value, na.rm=T)) |> 
    mutate(Faculty=factor(Faculty, levels=faculty_levels |> arrange(tot) |> pull(Faculty))) |> 
    ggplot(aes(y=Faculty, x=tot)) +
    geom_col(aes(fill=Role)) +
    geom_text(data=faculty_levels |> 
                mutate(tot=if_else(tot>1e-6, paste0("£", round(tot/1e6,2), "m"), paste0("£", tot/1e3, "k") )), 
              aes(label=tot, x=if_else(Faculty=="Medicine & Health", 60*1e+6, 60*1e+6)), hjust="right", colour="#525252") +
  
     # annotate("richtext", x=70*1e+6,y=7.5, hjust="left",vjust="top", label.colour = NA, family="Avenir", size=5, colour="#525252", fill="transparent",
     #       label="<span style='font-size: 20px;'> Nov 24 -- May 25 </span> <br>
     #       <span style='font-family:\"Avenir Heavy\"'>£9.15m</span> ~ 7 new awards <br>
     #       <span style='font-family:\"Avenir Heavy\"'>£1.7m</span> ~ 5 pending</span> <br>
     #       <span style='font-family:\"Avenir Heavy\"'>~75%</span> involves LASER</span> <br>" ) + 
  
  
  # annotate("richtext", x=70*1e+6,y=3.5, hjust="left",vjust="top", label.colour = NA, family="Avenir", size=4, colour="#525252", fill="transparent",
  #          label="Projects may: <br>
  #          -- use Laser <br>-- employ LIDA DS / DAT <br>-- have LIDA researcher as P/Co-I <br>-- written w/ LIDA RIS") +
  # 
  #   
  #   annotate("richtext", x=14*1e+6,y=5.3, hjust="left",vjust="top", label.colour = NA, family="Avenir", size=4, colour="#525252", fill="transparent",
  #          label="starts after<br>Nov 24") + 
  # 
  # annotate("curve", x=18*1e+6, xend=10*1e+6, y=5.3, yend=6, linewidth=.2, colour="#525252", arrow = arrow(length = unit(0.02, "npc")), curvature = 0.4 )  +
  
  labs(title="Live awards", caption="Data to May 2025") +
  
    scale_fill_manual(values=c("#bdbdbd", "#525252")) +
    scale_x_continuous(
      # labels=scales::label_dollar(scale = 1e-6, prefix = "£", suffix = "m"), 
      # breaks = c(15*1e+6, 30*1e+6, 45*1e+6),
      limits=c(0,1*1e+8 - 15*1e+6), 
      expand = c(0, 0)
      ) +
    theme(
      axis.title.x=element_blank(), axis.title.y=element_blank(), legend.title = element_blank(),
      axis.text.x=element_blank(), axis.line = element_blank(), axis.text.y=element_text(size=14),  plot.caption = element_text(hjust = 0)
    )


# add_row(home="Business", Faculty="Medicine & Health", tot=0, lab="MH") |> 
# add_row(home="Business", Faculty="Environment", tot=0, lab="E") |> 
# add_row(home="Business", Faculty="Social Sciences", tot=0, lab="SS") |>
# add_row(home="Business", Faculty="Engineering & Physical Sci.", tot=0, lab="EPS") |>  
# add_row(home="Business", Faculty="Arts, Humanities and Cultures", tot=0, lab="AHC") |> 
# add_row(home="Business", Faculty="Biological Sciences", tot=0, lab="BS") |> 
# add_row(home="Business", Faculty="Business", tot=0, lab="LUBS") |> 
# add_row(home="Medicine & Health", Faculty="Medicine & Health", tot=0, lab="MH") |> 
# add_row(home="Medicine & Health", Faculty="Environment", tot=0, lab="E") |> 
# add_row(home="Medicine & Health", Faculty="Social Sciences", tot=0, lab="SS") |>
# add_row(home="Medicine & Health", Faculty="Engineering & Physical Sci.", tot=0, lab="EPS") |>  
# add_row(home="Medicine & Health", Faculty="Arts, Humanities and Cultures", tot=0, lab="AHC") |> 
# add_row(home="Medicine & Health", Faculty="Biological Sciences", tot=0, lab="BS") |> 
# add_row(home="Medicine & Health", Faculty="Business", tot=0, lab="LUBS") |> 
# 
# add_row(home="Environment", Faculty="Medicine & Health", tot=0, lab="MH") |> 
# add_row(home="Environment", Faculty="Environment", tot=0, lab="E") |> 
# add_row(home="Environment", Faculty="Social Sciences", tot=0, lab="SS") |>
# add_row(home="Environment", Faculty="Engineering & Physical Sci.", tot=0, lab="EPS") |>  
# add_row(home="Environment", Faculty="Arts, Humanities and Cultures", tot=0, lab="AHC") |> 
# add_row(home="Environment", Faculty="Biological Sciences", tot=0, lab="BS") |> 
# add_row(home="Environment", Faculty="Business", tot=0, lab="LUBS") |> 
# 
# add_row(home="Social Sciences", Faculty="Medicine & Health", tot=0, lab="MH") |> 
# add_row(home="Social Sciences", Faculty="Environment", tot=0, lab="E") |> 
# add_row(home="Social Sciences", Faculty="Social Sciences", tot=0, lab="SS") |>
# add_row(home="Social Sciences", Faculty="Engineering & Physical Sci.", tot=0, lab="EPS") |>  
# add_row(home="Social Sciences", Faculty="Arts, Humanities and Cultures", tot=0, lab="AHC") |> 
# add_row(home="Social Sciences", Faculty="Biological Sciences", tot=0, lab="BS") |> 
# add_row(home="Social Sciences", Faculty="Business", tot=0, lab="LUBS") |> 
# 
# add_row(home="Engineering & Physical Sci.", Faculty="Medicine & Health", tot=0, lab="MH") |> 
# add_row(home="Engineering & Physical Sci.", Faculty="Environment", tot=0, lab="E") |> 
# add_row(home="Engineering & Physical Sci.", Faculty="Social Sciences", tot=0, lab="SS") |>
# add_row(home="Engineering & Physical Sci.", Faculty="Engineering & Physical Sci.", tot=0, lab="EPS") |>  
# add_row(home="Engineering & Physical Sci.", Faculty="Arts, Humanities and Cultures", tot=0, lab="AHC") |> 
# add_row(home="Engineering & Physical Sci.", Faculty="Biological Sciences", tot=0, lab="BS") |> 
# add_row(home="Engineering & Physical Sci.", Faculty="Business", tot=0, lab="LUBS") |> 
# 
# add_row(home="Arts, Humanities and Cultures", Faculty="Medicine & Health", tot=0, lab="MH") |> 
# add_row(home="Arts, Humanities and Cultures", Faculty="Environment", tot=0, lab="E") |> 
# add_row(home="Arts, Humanities and Cultures", Faculty="Social Sciences", tot=0, lab="SS") |>
# add_row(home="Arts, Humanities and Cultures", Faculty="Engineering & Physical Sci.", tot=0, lab="EPS") |>  
# add_row(home="Arts, Humanities and Cultures", Faculty="Arts, Humanities and Cultures", tot=0, lab="AHC") |> 
# add_row(home="Arts, Humanities and Cultures", Faculty="Biological Sciences", tot=0, lab="BS") |> 
# add_row(home="Arts, Humanities and Cultures", Faculty="Business", tot=0, lab="LUBS") |> 
# 
# add_row(home="Biological Sciences", Faculty="Medicine & Health", tot=0, lab="MH") |> 
# add_row(home="Biological Sciences", Faculty="Environment", tot=0, lab="E") |> 
# add_row(home="Biological Sciences", Faculty="Social Sciences", tot=0, lab="SS") |>
# add_row(home="Biological Sciences", Faculty="Engineering & Physical Sci.", tot=0, lab="EPS") |>  
# add_row(home="Biological Sciences", Faculty="Arts, Humanities and Cultures", tot=0, lab="AHC") |> 
# add_row(home="Biological Sciences", Faculty="Biological Sciences", tot=0, lab="BS") |> 
# add_row(home="Biological Sciences", Faculty="Business", tot=0, lab="LUBS") |> 

pi_faculty <- dat |> rename(value=`Leeds Price (£)`) |> 
  filter(
    `Phase Type`=="Live Award", 
    str_detect(Faculty, "Faculty of "),
    Grant %in% (grants |> pull(Grant))
  ) |>
  mutate(Faculty=str_remove(Faculty, "Faculty of ")) |> 
  group_by(Grant) |> summarise(home = first(Faculty))


coIs <- dat |> 
  rename(value=`Leeds Price (£)`) |> 
  filter(
    `Phase Type`=="Live Award", 
    str_detect(Faculty, "Faculty of "),
    Grant %in% (grants |> pull(Grant))
  ) |>
  mutate(
    Faculty=str_remove(Faculty, "Faculty of "),
    award_date=parse_date_time(`Research Start`, "dmy"), 
    is_new=if_else(award_date > as.Date("2024-10-01"), "Starts post Nov 24", "Starts pre Nov 24")
  ) |> 
  left_join(pi_faculty) |> filter(Role!="PI") |> 
  group_by(home, Faculty) |> 
  summarise(tot=sum(value, na.rm=T), lab="") |> ungroup() |> 
  
  add_row(home="Business", Faculty="Medicine & Health", tot=0, lab="MH") |>
  add_row(home="Business", Faculty="Environment", tot=0, lab="E") |>
  add_row(home="Business", Faculty="Social Sciences", tot=0, lab="SS") |>
  add_row(home="Business", Faculty="Engineering & Physical Sci.", tot=0, lab="EPS") |>
  add_row(home="Business", Faculty="Arts, Humanities and Cultures", tot=0, lab="AHC") |>
  add_row(home="Business", Faculty="Biological Sciences", tot=0, lab="BS") |>
  add_row(home="Business", Faculty="Business", tot=0, lab="LUBS") |>
  
  
  mutate(Faculty=factor(Faculty, levels=faculty_levels |> arrange(-tot) |> pull(Faculty)),
         home=factor(home, levels=faculty_levels |> arrange(-tot) |> pull(Faculty)),
         faculty_lab = case_when(Faculty == "Medicine & Health" ~ "MH",
                                 Faculty == "Environment" ~ "E",
                                 Faculty == "Social Sciences" ~ "SS",
                                 Faculty == "Engineering & Physical Sci." ~ "EPS",
                                 Faculty == "Biological Sciences" ~ "BS",
                                 Faculty ==  "Arts, Humanities and Cultures" ~ "AHC",
                                 Faculty == "Business" ~ "LUBS")
         ) |> ungroup() |> 
  group_by(home) |> 
  mutate(local_max=max(tot)) |> 
  ggplot(aes(x=Faculty, y=tot)) +
  geom_col(fill="#bdbdbd") +
  geom_text(data=. %>% filter(home!="Business", Faculty != home), 
            aes(label=faculty_lab, x=Faculty, y=.5*local_max), hjust="center", vjust="bottom", colour="#525252", size=2.2) +
  geom_text(data=. %>% filter(home!="Business", Faculty == home), 
            aes(label=faculty_lab, x=Faculty, y=.5*local_max), hjust="center", vjust="bottom", colour="#525252", size=2.2, family="Avenir Black") +
  
  geom_text(data= . %>% filter(home!="Business") %>%
              mutate(tot_lab=if_else(tot>1e-6, paste0("£", round(tot/1e6,2), "m"), paste0("£", tot/1e3, "k") )), 
            aes(label=tot_lab, x=Faculty, y=.32*local_max), hjust="center", colour="#525252", size=1.8) +
  
  
  facet_grid(home~., scales="free_y", space="free_x") +
  geom_hline(yintercept = 0, color = "#525252", linewidth = 0.2) + 
    scale_y_continuous(expand = c(0, 0)) +
    scale_x_discrete(labels = c("MH", "E", "SS", "EPS", "AHC", "BS", "LUBS")) +
    labs(title="CoI value") +
    theme(
      axis.line = element_blank(),
      plot.subtitle = element_text(family="Avenir"),
      axis.title.y = element_blank(), axis.text = element_blank(), strip.text = element_blank(), axis.title.x = element_blank()
    )

p2 <- plot + coIs + plot_layout(widths=c(1,.9))

aspect=8/4

t <- ggplot() +
  annotation_custom(cowplot::as_grob(p2), 0, 1*aspect, 0, 1) +
  annotate("richtext", x=1.32,y=.35, label=
             "**Note**<br>
 The CoI breakdown shows the £ value assigned to CoIs only. These raw<br>
 values are small as, on average, 64% of a project's value is assigned<br>
 to PIs. This share often becomes smaller in projects where the CoI is<br> 
 from a different faculty to the PI -- money to support PDRAs is more<br>
 likely assigned to the faculty of the PI.<br> 
 <br>
 So from this: <br>
  -- MH has CoIs on projects PI'd in four other faculties.<br>
           -- EPS and MH have largest exchange of PIs and CoIs.<br><br>
*To qualify as 'LIDA', projects either: use Laser, have a LIDA* <br>
           *researcher as P/CoI, involve LIDA RIS.*", 
           hjust="left", vjust="top", family="Avenir", fill = "#f0f0f0", label.color = NA, size=2) +
  scale_x_continuous(limits=c(0, 1*aspect), expand = c(0, 0)) +
  scale_y_continuous(limits=c(0, 1), expand = c(0, 0)) +
  theme(
    axis.text = element_blank(),
    axis.line = element_blank(),
    axis.title.x = element_blank(),
    axis.title.y = element_blank()
  )


#ggsave("lida_awards.png", plot, width=9, height=4, dpi=600)
ggsave("lida_awards3.png", t, width=8, height=4, dpi=600)

  dat |> 
  rename(value=`Leeds Price (£)`) |> 
  filter(
    `Phase Type`=="Live Award", 
    # str_detect(Faculty, "Faculty of "),
    Grant %in% (grants |> pull(Grant))
  ) |>
  mutate(
    Faculty=str_remove(Faculty, "Faculty of "),
    award_date=parse_date_time(`Research Start`, "dmy"), 
    is_new=award_date > as.Date("2024-10-01")
  ) |> 
  group_by(Faculty, is_new) |> 
  summarise(tot=n()) |> 
  ggplot() +
  geom_col(aes(y=Funder, x=tot, fill=is_new)) +

  
  

  

dat |> mutate(date=parse_date_time(`Research Start`, "dmy")) |> 
  filter(year(date) > 2024) |> View()
