library(here)
library(tidyverse)
library(ggtext)
source(here("clean_theme.R"))

# Data, Source: Nyhan and Reifler, 2017
# Data: values are approximate, read off the chart
# Source: Nyhan and Reifler, 2017
df <- tribble(
  ~group,                         ~condition,      ~pct_disbelieve,
  "Moderate or weak Republicans", "Control group", 49,
  "Moderate or weak Republicans", "Paragraph",     33,
  "Moderate or weak Republicans", "Chart",         10,
  "Strong Republicans",           "Control group", 35,
  "Strong Republicans",           "Paragraph",     42,
  "Strong Republicans",           "Chart",         11
) |>
  mutate(
    group = fct_inorder(group),
    condition = fct_inorder(condition)
  )

all_levels <- levels(df$condition)

fill_cols <- c(
  "Control group" = "#99CEDB",
  "Paragraph"     = "#386CA0",
  "Chart"         = "#D73A31"
)

x_labels <- c(
  "Control group" = "Control group",
  "Paragraph"     = "Paragraph",
  "Chart"         = "<span style='color:#D73A31; font-family:Avenir-Black'>Chart</span>"
)

# Draw the chart with the first `n` bars (and labels) visible
plot_step <- function(n) {
  df |>
    # All bars stay in the data (so spacing never changes); unrevealed ones
    # are simply drawn fully transparent
    mutate(bar_alpha = if_else(as.integer(condition) <= n, 1, 0)) |>
    ggplot(aes(x = condition, y = pct_disbelieve, fill = condition, alpha = bar_alpha)) +
    geom_col(width = 0.77, show.legend = FALSE) +
    facet_wrap(vars(group)) +
    scale_fill_manual(values = fill_cols) +
    scale_alpha_identity() +
    # Labels for unrevealed bars are blanked
    scale_x_discrete(
      labels = replace(x_labels, seq_along(x_labels) > n, "")
    ) +
    scale_y_continuous(
      limits = c(0, 50),
      breaks = seq(0, 50, 10),
      labels = \(x) if_else(x == 50, "50%", as.character(x)),
      expand = expansion(mult = c(0, 0.02))
    ) +
    labs(
      title = if (n == length(all_levels)) {
        "<span style='color:#D73A31; font-family:Avenir-Black'>Charts</span><span style='font-family:Avenir'> change minds</span>"
      } else {
        "<span style='font-family:Avenir-Black'>Charts</span><span style='font-family:Avenir'> change minds</span>"
      },
      subtitle = "Share of people who do not believe global warming is happening, by partisan<br>identity and whether they were shown a paragraph, a chart or neither",
      caption = "Source: Nyhan and Reifler, 2017",
      x = NULL, y = NULL
    ) +
    # theme_minimal(base_size = 14) +
    theme(
      plot.title = element_markdown(size = rel(1.6), face = "bold", hjust = 0),
      plot.subtitle = element_markdown(colour = "grey25", size = rel(1.1),
                                       lineheight = 1.2, margin = margin(b = 15)),
      plot.title.position = "plot",
      plot.caption = element_text(colour = "grey25", hjust = 0, margin = margin(t = 15)),
      plot.caption.position = "plot",
      strip.text = element_text(size = rel(1.2), colour = "grey20", margin = margin(b = 8)),
      axis.text.x = element_markdown(colour = "grey30"),
      axis.text.y = element_text(colour = "grey40"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_line(colour = "grey92"),
      axis.line.x = element_line(colour = "grey70", linewidth = 0.6),
      panel.spacing.x = unit(1.5, "lines")
    )
}

# View one step
plot_step(3)

# Export every step at an identical size so the slides line up when flipped through
walk(
  seq_along(all_levels),
  \(n) ggsave(
    sprintf("charts_change_minds_step%d.png", n),
    plot_step(n),
    width = 8, height = 4.8, dpi = 300
  )
)



cases <- read_csv(here("../", "../", "vis4sds", "files", "csv", "cases.csv"))
deaths <- read_csv(here("../", "../", "vis4sds","files", "csv", "deaths.csv"))
admissions <- read_csv(here("../", "../", "vis4sds","files", "csv", "admissions.csv"))

young_cases <- cases |> select(age) |> unique() |> slice(5:13,15,16) |> pull(age)
old_cases <-   cases |> select(age) |> unique() |> slice(19:21) |> pull(age)
young_admissions <- c("18_to_64")
old_admissions <- c("85+")
young_deaths <- deaths |> select(age) |> unique() |> slice(5:13,15,16)  |> pull(age)
old_deaths <- deaths |> select(age) |> unique() |> slice(19:21) |> pull(age)


cases <- cases |> 
  select(age, date, count=cases) |> mutate(type="cases") |> 
  mutate(age= case_when(
    age %in% young_cases ~ "young",
    age %in% old_cases ~ "old",
    TRUE ~ NA)) |> filter(!is.na(age))
deaths <- deaths |> 
  select(age, date, count=deaths) |> mutate(type="deaths") |> 
  mutate(age= case_when(
    age %in% young_deaths ~ "young",
    age %in% old_deaths ~ "old",
    TRUE ~ NA)) |> filter(!is.na(age))
admissions <- admissions |> 
  select(age, date, count=value) |> mutate(type="hospitalisations") |> 
  mutate(age= case_when(
    age %in% young_admissions ~ "young",
    age %in% old_admissions ~ "old",
    TRUE ~ NA)) |> filter(!is.na(age)) |> 
  group_by(age) |> 
  arrange(date) |> 
  mutate(count=count-lag(count,1))

effect_data <- bind_rows(cases, admissions, deaths)


effect_data <- effect_data |> 
  group_by(type, age, date) |> 
  summarise(count=sum(count)) |> 
  mutate(
    #count=log(count),
    rolling=slider::slide_mean(count, before=7)
  ) |> ungroup() |> 
  filter(date >= "2020-12-20" & date <= "2021-04-05") |>  
  group_by(type, age) |> 
  mutate(rolling_rescaled=rolling/max(rolling)) |> ungroup() 


start_cases <- "2021-01-28"
start_admissions <- "2021-01-18"

effect_data <- effect_data |> 
  mutate(type=factor(
    type, levels=c("cases", "hospitalisations", "deaths"),
    labels=c("Cases", "Hospital admissions", "Deaths"))) 


title_text <- 
  "<span style='font-family:\"Avenir Black\"'>The UK's vaccine effect:</span> cases, hospital admissions and deaths are<br>
  now falling much faster in older groups than younger ones"
subtitle_text <- "Cases, hospitalisations and deaths as a percentage of winter peak, by age group (log scale)"

plot <- effect_data |> 
  ggplot() +
  geom_line(aes(x=date, y=rolling_rescaled, colour=age, group=age)) +
  # geom_ribbon(
  #   data =  . %>%
  #     pivot_wider(id_cols=c(type, date), names_from=age, values_from=rolling_rescaled) %>%
  #     filter(
  #       (type == "Cases" & date >= lubridate::as_date("2021-02-21")) |
  #       (type == "Hospital admissions" & date >= lubridate::as_date("2021-01-17")) |
  #         (type == "Deaths" & date >= lubridate::as_date("2021-01-25"))
  #     ),
  #   aes(x=date, ymin=old, ymax=young), fill="#5F6D28", alpha=.4
  # ) +
  
  # geom_vline(xintercept=lubridate::as_date("2021-01-06"), linewidth=.3) +
  # annotate("text", x=lubridate::as_date("2021-01-05"), y=.05, hjust=1, vjust=1,
  #          label="Lockdown\nbegins", size=2) +
  # 
  # geom_vline(xintercept=lubridate::as_date("2021-01-17"), linetype="dashed", 
  #            linewidth=.4, colour="#5F6D28") +
  # annotate("text", x=lubridate::as_date("2021-01-18"), colour="#5F6D28", y=.05, hjust=0, vjust=1,
  #          label="First dose\ngiven to 50%\nof age 50+", size=2, alpha=1) +
  
  # geom_text(
  #   data = . %>% filter(type=="Cases", date==as_date("2021-04-01")) %>% slice(1),
  #   aes(x=date, y=.06), label="Vaccine\neffect", hjust=1, vjust=1, family="Avenir Black", colour="#5F6D28", size=2.5
  # ) +
  
  geom_text(
    data = effect_data %>% filter(date==as_date("2021-04-04")) %>% 
      mutate(label=case_when(
        (type=="Cases" & age == "old") ~ "Age 80+",
        (type=="Cases" & age == "young") ~ "Age 15-69",
        (type=="Deaths" & age == "old") ~ "80+",
        (type=="Deaths" & age == "young") ~ "15-69",
        (type=="Hospital admissions" & age == "old") ~ "85+",
        (type=="Hospital admissions" & age == "young") ~ "18-64",
        TRUE ~ NA),
        rolling_rescaled=if_else(age=="old", rolling_rescaled-.001, rolling_rescaled+.05)
      ),
    aes(x=date, y=rolling_rescaled, colour=age, label=label), hjust=1, vjust=1, family="Avenir Black", size=2.5
  ) +
  
  # geom_text(
  #   data = . %>% filter(type=="Cases", date==as_date("2021-04-01")) %>% slice(1),
  #   aes(x=date, y=.06), label="Vaccine\neffect", hjust=1, vjust=1, family="Avenir Black", colour="#5F6D28", size=2.5
  # ) +
  
  
  facet_wrap(~type) +
  
  labs(title=title_text, subtitle = subtitle_text) +
  
  scale_x_date(
    breaks=c(lubridate::as_date("2020-12-20"), lubridate::as_date("2021-04-05")), 
    labels=c("Dec 20", "Apr 5"), expand=c(0,0)) +
  # scale_y_continuous(
  #   limits=c(0,1),
  #   breaks=c(.05,.1,.2,.5,1), 
  #   labels=c("5","10","20","50","100"), 
  #   expand=c(0,0)) +
  scale_y_log10(limits=c(.01,1),
                breaks=c(.05,.1,.2,.5,1),
                labels=c("5","10","20","50","100"),
                expand=c(0,0)) +
  
  scale_colour_manual(values=c("#355399", "#CE6882"), guide="none") +
  
  
  theme(
    axis.line.y = element_blank(),
    strip.text.x = element_text(hjust=0, size=9, family="Avenir Black"),
    panel.grid.major.y = element_line(colour="#e0e0e0", linewidth=0.15),
    plot.title = element_markdown(size=12),
   # plot.title = element_blank(),
    plot.subtitle = element_markdown(size=9.5, family="Avenir Book"),
    axis.title.y = element_blank(),
    axis.title.x = element_blank(),
    axis.text.x = element_text(hjust=c(0,1), size=8),
    axis.text.y = element_text(hjust=0, size=8),
    axis.ticks.x = element_line(colour="#000000", linewidth=0.15)
  )


plot
ggsave(here("vaccine_effect0_0.png"), plot, width=7.8, height=3.5, dpi=300)


od_pairs_21 <- od_pairs_21 |> 
  transmute(
    msoa_workplace=`MSOA of workplace code`,
    msoa_home=`Middle layer Super Output Areas code`,
    social_grade=`Approximated social grade (5 categories) label`,
    count=Count
  ) |> 
  filter(social_grade!= "Does not apply")

od_pairs_11 <- od_pairs_11 |>
  transmute(
    destination,
    origin,
    AB=AB,
    count=AB + C1 + C2 + DE
  ) |> 
  left_join(msoa_lookup |> select(MSOA11CD, MSOA11NM, LAD11NM), by=c("origin"="MSOA11NM")) |> 
  rename(msoa_home=MSOA11CD, o_bor=LAD11NM) |> 
  filter(o_bor %in% (london_boroughs |> pull(area_name))) |> 
  left_join(msoa_lookup |> select(MSOA11CD, MSOA11NM, LAD11NM), by=c("destination"="MSOA11NM")) |> 
  rename(msoa_work=MSOA11CD, d_bor=LAD11NM) |> 
  filter(d_bor %in% (london_boroughs |> pull(area_name))) |> 
  group_by(o_bor, d_bor) |> 
  summarise(prof=sum(AB), non_prof=sum(count)-prof) |> 
  ungroup()


od_pairs_21 <- od_pairs_21 |> 
  left_join(lookups |> 
              select(msoa21cd, ladnm, ladcd) |> unique(), 
            by=c("msoa_workplace"="msoa21cd")) |> 
  filter(ladcd %in% (london_boroughs |> pull(area_code))) |> 
  rename(ladcd_work=ladcd, ladnm_work=ladnm) |> 
  left_join(lookups |> 
              select(msoa21cd, ladcd, ladnm) |> unique(), 
            by=c("msoa_home"="msoa21cd")) |> 
  filter(ladcd %in% (london_boroughs |> pull(area_code))) |> 
  rename(ladcd_home=ladcd, ladnm_home=ladnm) |> 
  group_by(ladcd_home, ladcd_work, ladnm_home, ladnm_work,  social_grade) |> 
  summarise(count=sum(count)) |> 
  ungroup()

od_pairs_21 <- od_pairs_21 |> 
  rename(
    o_bor=ladnm_home,
    d_bor=ladnm_work
  ) |> 
  mutate(is_prof=social_grade=="AB Higher and intermediate managerial/administrative/professional occupations")


# Jobs
jobs_21 <- od_pairs_21 |> 
  mutate(prof=if_else(is_prof, count, 0), non_prof=count-prof) |> 
  group_by(d_bor) |> 
    mutate(
      prof_total=sum(prof), non_prof_total=sum(non_prof), 
      prof_local=if_else(o_bor==d_bor, prof/prof_total,0),
      non_prof_local=if_else(o_bor==d_bor, non_prof/non_prof_total,0)
    ) |> 
  ungroup()  |> group_by(d_bor) |> 
  summarise(
    # Prof Jobs filled by local residents.
    prof_total=sum(prof),
    prof_max=max(prof),
    prof_local=max(prof_local),
    # Non-prof Jobs filled by local residents.
    non_prof_total=sum(non_prof),
    non_prof_max=max(non_prof),
    non_prof_local=max(non_prof_local)
    ) |> 
  mutate(year=2021, type="jobs") |> 
  ungroup() 

jobs_11 <- od_pairs_11 |> 
  # mutate(prof=if_else(is_prof, count, 0), non_prof=count-prof) |> 
  group_by(d_bor) |> 
  mutate(
    prof_total=sum(prof), non_prof_total=sum(non_prof), 
    prof_local=if_else(o_bor==d_bor, prof/prof_total,0),
    non_prof_local=if_else(o_bor==d_bor, non_prof/non_prof_total,0)
  ) |> 
  ungroup()  |> group_by(d_bor) |> 
  summarise(
    # Prof Jobs filled by local residents.
    prof_total=sum(prof),
    prof_max=max(prof),
    prof_local=max(prof_local),
    # Non-prof Jobs filled by local residents.
    non_prof_total=sum(non_prof),
    non_prof_max=max(non_prof),
    non_prof_local=max(non_prof_local),
  ) |> 
  mutate(year=2011, type="jobs") |> 
  ungroup() 



workers_21 <- od_pairs_21 |> 
  mutate(prof=if_else(is_prof, count, 0), non_prof=count-prof) |> 
  group_by(o_bor) |> 
  mutate(
    prof_total=sum(prof), non_prof_total=sum(non_prof), 
    prof_local=if_else(o_bor==d_bor, prof/prof_total,0),
    non_prof_local=if_else(o_bor==d_bor, non_prof/non_prof_total,0)
  ) |> 
  ungroup()  |> group_by(o_bor) |> 
  summarise(
    # Prof Jobs filled by local residents.
    prof_total=sum(prof),
    prof_max=max(prof),
    prof_local=max(prof_local),
    # Non-prof Jobs filled by local residents.
    non_prof_total=sum(non_prof),
    non_prof_max=max(non_prof),
    non_prof_local=max(non_prof_local),
  ) |> 
  mutate(year=2021, type="workers") |> 
  ungroup() 


workers_11 <- od_pairs_11 |> 
  # mutate(prof=if_else(is_prof, count, 0), non_prof=count-prof) |> 
  group_by(o_bor) |> 
  mutate(
    prof_total=sum(prof), non_prof_total=sum(non_prof), 
    prof_local=if_else(o_bor==d_bor, prof/prof_total,0),
    non_prof_local=if_else(o_bor==d_bor, non_prof/non_prof_total,0)
  ) |> 
  ungroup()  |> group_by(o_bor) |> 
  summarise(
    # Prof Jobs filled by local residents.
    prof_total=sum(prof),
    prof_max=max(prof),
    prof_local=max(prof_local),
    # Non-prof Jobs filled by local residents.
    non_prof_total=sum(non_prof),
    non_prof_max=max(non_prof),
    non_prof_local=max(non_prof_local),
  ) |> 
  mutate(year=2011, type="workers") |> 
  ungroup() 


# jobs_11 <- od_pairs |> 
#   mutate(prof=if_else(is_prof, count, 0), non_prof=count-prof) |> 
#   #group_by(o_bor, d_bor) |> 
#   #summarise(prof=sum(prof), non_prof=sum(count)-prof) |> 
#   group_by(d_bor) |> 
#   mutate(
#     # Prof Jobs filled by local residents.
#     prof_total=sum(prof),
#     prof_local=if_else(o_bor==d_bor, (prof/prof_total),0),
#     prof_max=max(prof),
#     prof_rank=row_number(desc(prof)),
#     prof_scaled=prof/prof_max,
#     # Non-prof Jobs filled by local residents.
#     non_prof_total=sum(non_prof),
#     non_prof_local=if_else(o_bor==d_bor, (non_prof/non_prof_total),0),
#     non_prof_rank=row_number(desc(non_prof)),
#     non_prof_max=max(non_prof),
#     bor_label=if_else(d_bor==o_bor,d_bor,""),
#     non_prof_scaled=non_prof/non_prof_max,
#     start_x=.47*cell_width
#   ) |> 
#   ungroup() |> 
#   mutate(year=2011)
# 
# workers_21 <- od_pairs_21 |> 
#   mutate(prof=if_else(is_prof, count, 0), non_prof=count-prof) |> 
#   #mutate(prof=if_else(is_prof, count, 0)) |> 
#   #group_by(o_bor, d_bor) |> 
#   #summarise(prof=sum(prof_count), non_prof=sum(count)-prof) |> 
#   group_by(o_bor) |> 
#   mutate(
#     # Prof Jobs filled by local residents.
#     prof_total=sum(prof),
#     prof_local=if_else(o_bor==d_bor, (prof/prof_total),0),
#     prof_max=max(prof),
#     prof_rank=row_number(desc(prof)),
#     prof_scaled=prof/prof_max,
#     # Non-prof Jobs filled by local residents.
#     non_prof_total=sum(non_prof),
#     non_prof_local=if_else(o_bor==d_bor,(non_prof/non_prof_total),0),
#     non_prof_rank=row_number(desc(non_prof)),
#     non_prof_max=max(non_prof),
#     bor_label=if_else(d_bor==o_bor,d_bor,""),
#     non_prof_scaled=non_prof/non_prof_max,
#     start_x=.47*cell_width,
#   ) |> 
#   ungroup() |> 
#   mutate(
#     across(c(prof:prof_max, prof_scaled,non_prof_total, non_prof_local, non_prof_max, non_prof_scaled, start_x), ~-.x),
#     year=2021
#     )
# 
# 
# workers_11 <- od_pairs |> 
#   mutate(prof=if_else(is_prof, count, 0), non_prof=count-prof) |> 
#   #mutate(prof_count=if_else(is_prof, count, 0)) |> 
#   #group_by(o_bor, d_bor) |> 
#   #summarise(prof=sum(prof_count), non_prof=sum(count)-prof) |> 
#   group_by(o_bor) |> 
#   mutate(
#     # Prof Jobs filled by local residents.
#     prof_total=sum(prof),
#     prof_local=if_else(o_bor==d_bor, (prof/prof_total),0),
#     prof_max=max(prof),
#     prof_rank=row_number(desc(prof)),
#     prof_scaled=prof/prof_max,
#     # Non-prof Jobs filled by local residents.
#     non_prof_total=sum(non_prof),
#     non_prof_local=if_else(o_bor==d_bor,(non_prof/non_prof_total),0),
#     non_prof_rank=row_number(desc(non_prof)),
#     non_prof_max=max(non_prof),
#     bor_label=if_else(d_bor==o_bor,d_bor,""),
#     non_prof_scaled=non_prof/non_prof_max,
#     start_x=.47*cell_width,
#   ) |> 
#   ungroup() |> 
#   mutate(
#     across(c(prof:prof_max, prof_scaled,non_prof_total, non_prof_local, non_prof_max, non_prof_scaled, start_x), ~-.x),
#     year=2011
#     )



# bar_unit <- cell_height/21

# live and work here 
# travel to another area 

# grid |>
#   inner_join(
#     jobs_21 |> 
#       filter(o_bor==d_bor), 
#     by = c("area_name" = "d_bor")
#   ) |> mutate(type="jobs") |> 
#   bind_rows(
#     grid |>
#       inner_join(
#         workers_21 |> 
#           filter(o_bor==d_bor), 
#         by = c("area_name" = "o_bor")
#       ) |> mutate(type="workers")  
#   ) |> 
#   ggplot() +
#   
#   geom_sf(
#     data=. %>% filter(type=="jobs"), 
#     fill = "#f0f0f0", linewidth=2, colour="#ffffff"
#     ) +
#   
#   geom_spoke(data=. %>% filter(type=="jobs"),
#              aes(x=x, y=y-.5*cell_height, 
#                  radius=cell_height, angle=get_radians(90),
#                  group=area_name), colour="#ffffff", linewidth=1) +
#   
#   # geom_spoke(
#   #   aes(x=x + prof_local*(.49*cell_width), 
#   #   y=y-.45*cell_height, radius=.9*cell_height, angle=get_radians(90),
#   #   group=area_name), colour="#40004b", linewidth=.1, alpha=.5) + 
#   
#   geom_rect(
#     aes(xmin=x+start_x,
#     xmax=x+start_x - prof_local*(.49*cell_width),
#     ymin=y-.45*cell_height, ymax=y+.45*cell_height), fill="#40004b", linewidth=0, alpha=.2) +
# 
#   # geom_spoke(
#   #   aes(
#   #   x=x + non_prof_local*(.49*cell_width), 
#   #   y=y-.45*cell_height, radius=.9*cell_height, angle=get_radians(90),
#   #   group=area_name), colour="#00441b", linewidth=.1, alpha=.5) +
#   
#   # geom_ribbon(
#   #   data=jobs_21 %>% left_join(grid |> st_drop_geometry(), by=c("d_bor"="area_name")) %>%
#   #     filter(prof_rank < 21) |> mutate(prof_jobs_scaled=if_else(prof_rank==20,0, prof_jobs_scaled)),
#   #   aes(
#   #     x=x+ prof_jobs_scaled*(.49*cell_width),
#   #     ymin=y-.45*cell_height, ymax=y-.45*cell_height+(prof_rank*bar_unit),
#   #     group=d_bor),
#   #   fill="#40004b", alpha=0.3) +
#   geom_rect(
#     aes(
#     xmin=x+start_x,
#     xmax=x+start_x - (non_prof_local*(.49*cell_width)),
#     ymin=y-.45*cell_height, ymax=y+.45*cell_height), fill="#00441b", linewidth=0, alpha=.2) +
# 
#   geom_path(
#     data=jobs_21 %>% left_join(grid |> st_drop_geometry(), by=c("d_bor"="area_name")) %>%
#       filter(prof_rank < 20) |> arrange(prof_rank),
#     aes(
#       x=x+ prof_scaled*(.49*cell_width),
#       y=y-.45*cell_height+(prof_rank*bar_unit),
#       group=d_bor),
#     colour="#40004b", alpha=0.3) +
#   
#   geom_path(
#     data=jobs_21 %>% left_join(grid |> st_drop_geometry(), by=c("d_bor"="area_name")) %>%
#       filter(non_prof_rank < 20) |> arrange(non_prof_rank),
#     aes(
#       x=x+ non_prof_scaled*(.49*cell_width),
#       y=y-.45*cell_height+(non_prof_rank*bar_unit),
#       group=d_bor),
#     colour="#00441b", alpha=0.3) +
#   
#   
#   geom_path(
#     data=workers_21 %>% left_join(grid |> st_drop_geometry(), by=c("d_bor"="area_name")) %>%
#       filter(prof_rank < 20) |> arrange(prof_rank),
#     aes(
#       x=x+ prof_scaled*(.49*cell_width),
#       y=y-.45*cell_height+(prof_rank*bar_unit),
#       group=d_bor),
#     colour="#40004b", alpha=0.3) +
#   
#   geom_path(
#     data=workers_21 %>% left_join(grid |> st_drop_geometry(), by=c("d_bor"="area_name")) %>%
#       filter(non_prof_rank < 20) |> arrange(non_prof_rank),
#     aes(
#       x=x+ non_prof_scaled*(.49*cell_width),
#       y=y-.45*cell_height+(non_prof_rank*bar_unit),
#       group=d_bor),
#     colour="#00441b", alpha=0.3) +
#   
#   theme_void()


prof_colour <- "#9970ab"
non_prof_colour <- "#5aae61"


grid |>
  inner_join(
    bind_rows(jobs_21, jobs_11),
    by = c("area_name" = "d_bor")
  ) |>  
  bind_rows(
    grid |>
      inner_join(
        bind_rows(workers_21, workers_11), 
        by = c("area_name" = "o_bor")) 
  ) |> 

  
  ggplot() +
  
  geom_sf(
    data=. %>% filter(type=="jobs", year==2011), 
    fill = "#f0f0f0", linewidth=2, colour="#ffffff"
  ) +
  
  geom_spoke(data=. %>% filter(type=="jobs", year==2011),
             aes(x=x-.4*cell_width, y=y, 
                 radius=cell_width*.8, angle=get_radians(0),
                 group=area_name), colour="#d9d9d9", linewidth=.2) +
  
  geom_path(
    data=. %>%
      mutate(
        x_pos=if_else(year==2021, x+.35*cell_width, x-.35*cell_width),
        y_pos=if_else(type=="jobs", y+.45*cell_height - prof_local*(.45*cell_height), y-.45*cell_height + prof_local*(.45*cell_height)),
        path_group=paste0(area_name,type)
      ),
    aes(
      x=x_pos,
      y=y_pos,
      group=path_group),
    colour=prof_colour, linewidth=.5, alpha=1) +

  geom_ribbon(
    data=. %>%
      mutate(
        x_pos=if_else(year==2021, x+.35*cell_width, x-.35*cell_width),
        y_pos=if_else(type=="jobs", y+.45*cell_height - prof_local*(.45*cell_height), y-.45*cell_height + prof_local*(.45*cell_height)),
        y_start=if_else(type=="jobs", y+.45*cell_height, y-.45*cell_height),
        path_group=paste0(area_name,type)
      ),
    aes(
      x=x_pos,
      ymin=y_start, ymax=y_pos,
      group=path_group),
    fill=prof_colour, alpha=0.3) +
  
  geom_path(
    data=. %>%
      mutate(
        x_pos=if_else(year==2021, x+.35*cell_width, x-.35*cell_width),
        y_pos=if_else(type=="jobs", y+.45*cell_height - non_prof_local*(.45*cell_height), y-.45*cell_height + non_prof_local*(.45*cell_height)),
        path_group=paste0(area_name,type)
      ),
    aes(
      x=x_pos,
      y=y_pos,
      group=path_group),
    colour=non_prof_colour, linewidth=.5, alpha=1) +
    
    geom_ribbon(
      data=. %>%
        mutate(
          x_pos=if_else(year==2021, x+.35*cell_width, x-.35*cell_width),
          y_pos=if_else(type=="jobs", y+.45*cell_height - non_prof_local*(.45*cell_height), y-.45*cell_height + non_prof_local*(.45*cell_height)),
          y_start=if_else(type=="jobs", y+.45*cell_height, y-.45*cell_height),
          path_group=paste0(area_name,type)
        ),
      aes(
        x=x_pos,
        ymin=y_start, ymax=y_pos,
        group=path_group),
      fill=non_prof_colour, alpha=0.3) +
  
  theme_void()



workers_plot <- grid |>
  inner_join(
    bind_rows(workers_21, workers_11),
    by = c("area_name" = "o_bor")
  ) |> 
  
  pivot_longer(
    cols=c(prof_local, non_prof_local), 
    values_to="prop", 
    names_to="occ_type") |> 
  
  ggplot() +
  
  geom_sf(
    data=. %>% filter(year==2011), 
    fill = "#f0f0f0", linewidth=2, colour="#ffffff"
  ) +
  
  geom_spoke(data=. %>% filter(year==2011),
             aes(x=x-.4*cell_width, y=y-.45*cell_height + .5*(.9*cell_height), 
                 radius=cell_width*.8, angle=get_radians(0),
                 group=area_name), colour="#d9d9d9", linewidth=.2) +
  
  geom_path(
    data=. %>%
      mutate(
        x_pos=if_else(year==2021, x+.35*cell_width, x-.35*cell_width),
        y_pos=y-.45*cell_height + prop*(.9*cell_height),
        group_var=paste0(area_name, occ_type)
      ),
    aes(
      x=x_pos,
      y=y_pos,
      group=group_var, colour=occ_type), linewidth=.5, alpha=1) +
  
  geom_ribbon(
    data=. %>%
      mutate(
        x_pos=if_else(year==2021, x+.35*cell_width, x-.35*cell_width),
        y_pos=y-.45*cell_height + prop*(.9*cell_height),
        y_start=y-.45*cell_height,
        group_var=paste0(area_name, occ_type)),
    aes(
      x=x_pos,
      ymin=y_start, ymax=y_pos,
      group=group_var, fill=occ_type), alpha=0.3) +
  
  geom_text(data=. %>% filter(year==2011),
            aes(x=x, y=y, label=abbreviate(area_name,3)),
            colour="#252525", alpha=.2, show.legend=FALSE, size=4.5, hjust="centre", family="Avenir Black")+
  
  
  geom_sf(data=river_grid, colour="#abb8cf", alpha=.6, linewidth=.8) +
  
  scale_colour_manual(values=c(non_prof_colour, prof_colour)) +
  scale_fill_manual(values=c(non_prof_colour, prof_colour)) +
  
  guides(fill="none", colour="none") +
  
  theme(
    axis.title.x=element_blank(),axis.title.y=element_blank(),
    axis.text = element_blank(), axis.line = element_blank()
  )
  
  #theme_void()


ggsave(filename=here("figs", "05", "workers_plot.png"), plot=workers_plot,width=6, height=4.7, dpi=600)



lmb_plot_worker <- grid |>
  inner_join(
    bind_rows(workers_21, workers_11),
    by = c("area_name" = "o_bor")
  ) |> 
  
  pivot_longer(
    cols=c(prof_local, non_prof_local), 
    values_to="prop", 
    names_to="occ_type") |> 
  
  filter(area_name=="Lambeth") |> 
  
  ggplot() +
  
  geom_sf(
    data=. %>% filter(year==2011), 
    fill = "#f0f0f0", linewidth=2, colour="#ffffff"
  ) +
  
  geom_spoke(data=. %>% filter(year==2011),
             aes(x=x-.4*cell_width, y=y-.45*cell_height + .5*(.9*cell_height), 
                 radius=cell_width*.8, angle=get_radians(0),
                 group=area_name), colour="#d9d9d9", linewidth=.2) +
  
  geom_path(
    data=. %>%
      mutate(
        x_pos=if_else(year==2021, x+.35*cell_width, x-.35*cell_width),
        y_pos=y-.45*cell_height + prop*(.9*cell_height),
        group_var=paste0(area_name, occ_type)
      ),
    aes(
      x=x_pos,
      y=y_pos,
      group=group_var, colour=occ_type), linewidth=.5, alpha=1) +
  
  geom_ribbon(
    data=. %>%
      mutate(
        x_pos=if_else(year==2021, x+.35*cell_width, x-.35*cell_width),
        y_pos=y-.45*cell_height + prop*(.9*cell_height),
        y_start=y-.45*cell_height,
        group_var=paste0(area_name, occ_type)),
    aes(
      x=x_pos,
      ymin=y_start, ymax=y_pos,
      group=group_var, fill=occ_type), alpha=0.3) +
  
  geom_text(data=. %>% filter(year==2011),
            aes(x=x, y=y, label=abbreviate(area_name,3)),
            colour="#252525", alpha=.2, show.legend=FALSE, size=7, hjust="centre", family="Avenir Black")+
  
  geom_text(data=. %>% mutate(x_pos=if_else(year==2021, x+.33*cell_width, x-.32*cell_width)),
            aes(x=x_pos, y=y+.32*cell_height, label=year),
            colour="#252525", alpha=.2, show.legend=FALSE, size=3, hjust="centre", vjust="bottom", family="Avenir Black")+
  
  
  scale_colour_manual(values=c(non_prof_colour, prof_colour)) +
  scale_fill_manual(values=c(non_prof_colour, prof_colour)) +
  
  guides(fill="none", colour="none") +
  
  theme(
    axis.title.x=element_blank(),axis.title.y=element_blank(),
    axis.text = element_blank(), axis.line = element_blank()
  )

ggsave(filename=here("figs", "05", "workers_plot_lmb.png"), plot=lmb_plot_worker,width=1.5, height=1.5, dpi=1000)


title <- "2011-2021 Census and travel-to-work"
title <- "<span style = 'color: #252525;'>Stay-at-home worked for </span> <br>
<span style = 'color: #9970ab; font-family:\"Avenir Black\"'>professionals (ABs)</span> <br>
<span style = 'color: #252525;'>more than<br></span><span style = 'color: #5aae61; font-family:\"Avenir Black\"'>clerical/manuals (C1-DEs)</span><br>"
subtitle <- "Covid-19 lockdowns shifted <br> 
the social geography <br> of travel-to-work <br>
--via Census 2011-2021"

subtitle <- "-- via Census 2011-2021"

expl1 <- "Line height ~ *self-containment*<br>
  % living and working in same borough"

expl_start <- "11% of <span style = 'color: #9970ab;'>**professional**</span> (AB) and 
<span style = 'color: #5aae61;'>**non-professional**</span><br> (C1, C2, DE) jobs <br>
accessed in borough by residents living in that borough"
  

img <- image_read(here("figs", "05", "workers_plot.png")) |> 
  image_fill('none') |> 
  as.raster()

img2 <- image_read(here("figs", "05", "workers_plot_lmb.png")) |> 
  image_fill('none') |> 
  as.raster()

aspect <- 3198/2401


library(showtext)
sysfonts::font_add(
  family = "Font Awesome 6 Brands", 
  regular = "/Users/rogerbeecham/Library/Fonts/FontAwesome6Brands-Regular-400.otf")
showtext_auto() 
## turn off if no longer needed
showtext_auto(FALSE)

github_icon <- "&#xf09b"
github_caption <- glue::glue(
  "<span style='font-family:\"Font Awesome 6 Brands\"; color: #525252'>{github_icon};</span>
  <span style='color: #525252; font-family:\"Iosevka\"'>rogerbeecham/gridmappr</span>"
)

paper_icon <- "&#x1f5b9"
paper_caption <- glue::glue(
  "<span style='font-family:\"Font Awesome 6 Brands\"; color: #525252'>{paper_icon};</span>
  <span style='color: #525252; font-family:\"Iosevka\"'>doi.org/10.1177/0308518X19850580
</span>"
)

data_icon <- "&#xf51e"
data_caption <- glue::glue(
  "<span style='font-family:\"Font Awesome 6 Free Solid\"; color: #525252'>{data_icon};</span>
  <span style='color: #525252; font-family:\"Iosevka\"'> Census 2011--2021
</span>"
)



t <- ggplot() +
  annotation_raster(img, 0.3, .3+1*aspect, 0, 1) +
  
  annotate("richtext", x=0,y=.95, label=title,
           fill = NA, label.color = NA, size=3.4, hjust="left", vjust="top", colour="#252525", family="Avenir Heavy") +
  
  # annotate("richtext", x=0,y=.19, label=subtitle,
  #          fill = NA, label.color = NA, size=2.3, hjust="left", vjust="top", colour="#252525", family="Avenir Medium") +
  # 
  annotation_raster(img2, 0.01, .25, .24, .43) +
  
  annotate("segment", x=.26, xend=.26, y=.24, yend=.4, linewidth=.12, colour="#252525", arrow = arrow(length = unit(0.006, "npc")) )  +
  
  annotate("richtext", x=.265,y=.36, label="% living<br> and working<br> in same borough",
           fill = NA, label.color = NA, size=1.8, hjust="left", vjust="top", family="Avenir Medium") +
  
  
  annotate("richtext", x=0.055,y=.295, label=
             "<span style = 'color: #5aae61;'>19</span>",
           fill = NA, label.color = NA, size=1.4, hjust="right", vjust="top", family="Avenir Heavy") +
  
  annotate("richtext", x=0.205,y=.33, label=
             "<span style = 'color: #5aae61;'>41</span>",
           fill = NA, label.color = NA, size=1.4, hjust="left", vjust="top", family="Avenir Heavy") +
  
  annotate("richtext", x=0.205,y=.4, label=
             "<span style = 'color: #9970ab;'>80</span>",
           fill = NA, label.color = NA, size=1.4, hjust="left", vjust="top", family="Avenir Heavy") +
  
  annotate("richtext", x=0.055,y=.275, label=
             "<span style = 'color: #9970ab;'>11</span>",
           fill = NA, label.color = NA, size=1.4, hjust="right", vjust="top", family="Avenir Heavy") +
  
  annotate("richtext", x=0,y=0.16, label=data_caption, fill = NA, label.color = NA, size=1.9, hjust="left") +
  annotate("richtext", x=0,y=0.08, label=github_caption, fill = NA, label.color = NA, size=1.9, hjust="left") +
  annotate("richtext", x=0,y=0.12, label=paper_caption, fill = NA, label.color = NA, size=1.9, hjust="left") +
  
  annotate("richtext", x=0.01,y=.7, label=
             "<span style = 'font-family:\"Avenir Black\"'>**80%**</span> of Lambeth<br> resident <span style = 'color: #9970ab; font-family:\"Avenir Black\"'>**ABs**</span><br> in 2021
             recorded<br> Lambeth as their <br> workplace, 
             but in<br> 2011 that figure<br> was
             <span style = 'font-family:\"Avenir Black\"'>11%</span>.",
           fill = NA, label.color = NA, size=2.3, hjust="left", vjust="top", family="Avenir Medium") +
  
  
  # annotate("richtext", x=0.01,y=.27, label=
  #            "In 2011 that figure<br> was
  #            <span style = 'font-family:\"Avenir Black\"'>11%</span> for <span style = 'color: #9970ab; font-family:\"Avenir Black\"'>**ABs**</span>",
  #          fill = NA, label.color = NA, size=2.6, hjust="left", vjust="top", family="Avenir Medium") +
  
  # annotate("richtext", x=0,y=.2, label=subtitle,
  #          fill = NA, label.color = NA, size=2.5, hjust="left", vjust="top", colour="#252525", family="Avenir Medium") +
  # 
  
  
  scale_x_continuous(limits=c(0, .3+1*aspect)) +
  scale_y_continuous(limits=c(0, 1.1)) +
  coord_equal() +
  theme(
    axis.text = element_blank(),
    axis.line = element_blank(),
    axis.title.x = element_blank(),
    axis.title.y = element_blank()
  )
ggsave(filename=here("figs", "05", "t.png"), plot=t,width=6, height=5, dpi=600)




# Areas for distributions.
geom_area(data=demand_side, aes(x=prof_rank, y=prof/prof_max_jobs), fill="#40004b", alpha=0.3)+




grid |>
  inner_join(
    nodes |> 
      group_by(la, is_prof, type) |> 
      summarise(count=sum(count)), 
    by = c("area_name" = "la")
  ) |> 
  mutate(
    is_prof = factor(if_else(is_prof, "professional", "non-professional"), levels = c("professional", "non-professional")),
    type = factor(type, levels = c("workers", "jobs")),
  ) |> 
  select(col,row,x, y, type, is_prof, count) |> ungroup() |> 
  pivot_wider(names_from="type", values_from="count") |> 
  mutate(ratio=jobs/(workers+jobs)) |> 
  ggplot() +
  #geom_sf(aes(x = x, y = y), fill = "#67a9cf", colour="#ffffff", linewidth=3) +
  geom_rect(aes(
    xmin=x-.45*cell_width, ymin=y-.45*cell_height,
    xmax=x+.45*cell_width, ymax=y+.45*cell_height
  ), fill="#ffffff", colour="#2166ac") +
  geom_rect(aes(
    xmin=x-.45*cell_width, ymin=y-.45*cell_height,
    xmax=x-.45*cell_width + ratio*cell_width, ymax=y+.45*cell_height
  ), fill="#2166ac") +
  facet_wrap(~is_prof) +
  theme(
    axis.text = element_blank(), axis.title.x = element_blank(), axis.title.y = element_blank()
  )

grid |>
  inner_join(
    nodes_d |> 
      group_by(la, is_prof, type) |> 
      summarise(count=sum(count), same_od=sum(same_od)), 
    by = c("area_name" = "la")
  ) |> 
  mutate(
    is_prof = factor(if_else(is_prof, "professional", "non-professional"), 
                     levels = c("professional", "non-professional")),
  ) |> 
  select(col,row,x, y, type, is_prof, count, same_od) |> ungroup() |> 
  mutate(ratio=same_od/(count+same_od)) |> 
  ggplot() +
  #geom_sf(aes(x = x, y = y), fill = "#67a9cf", colour="#ffffff", linewidth=3) +
  geom_rect(aes(
    xmin=x-.45*cell_width, ymin=y-.45*cell_height,
    xmax=x+.45*cell_width, ymax=y+.45*cell_height
  ), fill="#ffffff", colour="#2166ac") +
  geom_rect(aes(
    xmin=x-.45*cell_width, ymin=y-.45*cell_height,
    xmax=x-.45*cell_width + ratio*cell_width, ymax=y+.45*cell_height
  ), fill="#2166ac") +
  facet_wrap(~is_prof) +
  theme(
    axis.text = element_blank(), axis.title.x = element_blank(), axis.title.y = element_blank()
  )
