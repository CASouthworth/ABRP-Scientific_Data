### Code for reproducing figures from Southworth, Winans, et al.: 'Demographic, behavioral,
### and ecological data from a long-term field study of wild baboons in Amboseli, Kenya.'

### necessary packages
library(dplyr)
library(ggplot2)
library(lubridate)
library(ggpubr)
library(readxl)
library(tidyverse)
library(cowplot)
library(ggarchery)
library(ggnewscale)
library(data.table)

### Figure 1: Weather patterns in Amboseli

hyear_weather <- read.csv("hydroyear_weather_data.csv", header = T)
hyear_weather$weather_station <- factor(hyear_weather$weather_station, levels = c("OT", "BC1", "BC2", "BC3", "BC4", "BC5", "BC6"))
hyear_weather <- hyear_weather[-1,] ##remove 1976 (incomplete year)

rain_color_pal <- rev(c(hcl.colors(7+1, palette = "Blues")[1:7]))
hot_color_pal <- rev(c(hcl.colors(7+1, palette = "Reds")[1:7]))


## Panel D: annual precipitation
yearly_precip_plot <- ggplot(data = hyear_weather) + geom_col(aes(x = hydroyear, y = sum_rain_mm, fill = weather_station), color = "black") + theme_classic() + scale_fill_manual(limits = rev, values = rev(rain_color_pal), breaks = rev) + xlab("Hydrological year") + ylab("Total precipitation (mm)") + labs(fill = "Weather station", title = "Annual precipitation variation", tag = "D") + theme(plot.title = element_text(hjust = 0.5)) + theme(axis.text = element_text(size = 12)) + theme(axis.title = element_text(size = 13)) + theme(legend.text = element_text(size = 12)) + theme(legend.title = element_text(size = 13))



## Panel C: annual temperature
hyear_temp <- subset(hyear_weather, weather_station != "BC6") ## remove data from BC6, which recorded anomalously high temperature readings

incomplete_years <- c(1992, 1997, 2003, 2004, 2021)
hyear_temp <- hyear_temp[-(which(hyear_temp$hydroyear %in% incomplete_years)),] ## remove data from years and stations in which the data for a single station did not span a full hydrological year


yearly_temp_plot <- ggplot(data = hyear_temp) + geom_point(aes(x = hydroyear, y = avg_tempmax_degc, shape = weather_station), size = 2) + geom_path(aes(x = hydroyear, y = avg_tempmax_degc, group = weather_station), color = "#B90E36") + theme_classic() + geom_point(aes(x = hydroyear, y = avg_tempmin_degc, shape = weather_station), size = 2) + geom_path(aes(x = hydroyear, y = avg_tempmin_degc, group = weather_station), color = "#3573B9") + xlab("Hydrological year") + ylab("Temperature (C)") + xlim(c(1977, 2023)) + labs(shape = "Weather station", title = "Annual temperature variation", tag = "C") + theme(plot.title = element_text(hjust = 0.5)) + theme(axis.text = element_text(size = 12)) + theme(axis.title = element_text(size = 13)) + theme(legend.text = element_text(size = 12)) + theme(legend.title = element_text(size = 13)) + geom_label(label = "Daily max.", x = 1981, y = 35.75) + geom_label(label = "Daily min.", x = 1981, y = 16.75) + ylim(c(12,37))


## Panel B: monthly precipitation
monthly_data <- read.csv("monthly_activity_diet_weather.csv", header = T)
monthly_rain_summary <- monthly_data %>%
  group_by(month) %>%
  summarise_at(vars(sum_rain_mm), list(rain_mean = mean, rain_sd = sd))
monthly_rain_summary$lower_sd <- monthly_rain_summary$rain_mean - monthly_rain_summary$rain_sd
monthly_rain_summary$lower_sd[c(1:3,6:10)] <- 0 ## replace negative values with zeros
monthly_rain_summary$upper_sd <- monthly_rain_summary$rain_mean + monthly_rain_summary$rain_sd

month <- c(1:12)
month_name <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
name_key <- as.data.frame(cbind(month, month_name))
name_key$month <- as.integer(name_key$month)
name_key$month_name <- factor(name_key$month_name, levels = c("Nov", "Dec", "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct"))
monthly_rain_summary <- merge(x = monthly_rain_summary, y = name_key, by.x = "month")

monthly_rain_plot <- ggplot(data = monthly_rain_summary) + geom_col(aes(x = month_name, y = rain_mean), fill = "#3573B9") + geom_errorbar(aes(x = month_name, ymin = lower_sd, ymax = upper_sd), width = 0.2) + xlab("Month") + ylab("Precipitation (mm)") + labs(title = "Monthly mean precipitation", tag = "B") + theme_classic() + theme(plot.title = element_text(hjust = 0.5)) + theme(axis.text = element_text(size = 12)) + theme(axis.title = element_text(size = 13)) + theme(legend.text = element_text(size = 12)) + theme(legend.title = element_text(size = 13)) + scale_x_discrete(breaks = levels(monthly_rain_summary$month_name)[seq(1,12,2)])


## Panel A: monthly temperature
monthly_temp_data <- subset(monthly_data, avg_tempmin_degc > 0)
monthly_temp_low_summary <- monthly_temp_data %>%
  group_by(month) %>%
  summarise_at(vars(avg_tempmin_degc), list(min_mean = mean, min_sd = sd))
monthly_temp_low_summary$lower_sd <- monthly_temp_low_summary$min_mean - monthly_temp_low_summary$min_sd
monthly_temp_low_summary$upper_sd <- monthly_temp_low_summary$min_mean + monthly_temp_low_summary$min_sd
monthly_temp_low_summary <- merge(x = monthly_temp_low_summary, y = name_key, by.x = "month")



monthly_temp_high_summary <- monthly_temp_data %>%
  group_by(month) %>%
  summarise_at(vars(avg_tempmax_degc), list(max_mean = mean, max_sd = sd))
monthly_temp_high_summary$lower_sd <- monthly_temp_high_summary$max_mean - monthly_temp_high_summary$max_sd
monthly_temp_high_summary$upper_sd <- monthly_temp_high_summary$max_mean + monthly_temp_high_summary$max_sd
monthly_temp_high_summary <- merge(x = monthly_temp_high_summary, y = name_key, by.x = "month")


monthly_temp_plot <- ggplot() + geom_point(data = monthly_temp_low_summary, aes(x = month_name, y = min_mean), color = "#3573B9") + geom_errorbar(data = monthly_temp_low_summary, aes(x = month_name, ymin = lower_sd, max = upper_sd), color = "#3573B9", width = 0.2) + geom_line(data = monthly_temp_low_summary, aes(x = month_name, y = min_mean, group = ""), color = "#3573B9") + geom_point(data = monthly_temp_high_summary, aes(x = month_name, y = max_mean), color = "#B90E36") + geom_errorbar(data = monthly_temp_high_summary, aes(x = month_name, ymin = lower_sd, max = upper_sd), color = "#B90E36", width = 0.2) + geom_line(data = monthly_temp_high_summary, aes(x = month_name, y = max_mean, group = ""), color = "#B90E36") + xlab("Month") + ylab("Temperature (C)") + labs(title = "Monthly mean temperature", tag = "A") + theme_classic() + theme(plot.title = element_text(hjust = 0.5)) + theme(axis.text = element_text(size = 12)) + theme(axis.title = element_text(size = 13)) + scale_x_discrete(breaks = levels(monthly_temp_high_summary$month_name)[seq(1,12,2)]) + geom_label(label = "Daily max.", aes(x = "Jan", y = 38.5)) + geom_label(label = "Daily min.", aes(x = "Jan", y = 18.75)) + ylim(c(10,38.75))



ggarrange(ggarrange(monthly_temp_plot, monthly_rain_plot, nrow = 1, ncol = 2), yearly_temp_plot, yearly_precip_plot, nrow = 3, ncol = 1)


### Figure 2: Group size & fissions over time
theme_set(theme_bw())

grp <- read.csv("hydroyear_grp_comp_activity_diet.csv", header = T)
grp_name <- sort(unique(grp$grp_name))
gid <- c("1.211", "1", "1.4", "1.221", "1.2", "1.2222", "1.11", "2", "2.21", "2.22", "2.1", "2.12", "2.11", "1.1", "1.21", "1.3", "1.12", "1.22", "1.222", "2.2", "1.2221") ### unique identifers for each group encoding information on group lineage (1.xx = Alto's group descendent, 2.xx = Hook's group descendent)
gid_key <- as.data.frame(cbind(grp_name, gid))
grp <- merge(x = grp, y = gid_key, by.x = "grp_name")

gid_key$name <- gid_key$grp_name

split <- read.csv("social_grp_history.csv", header = T)
split <- merge(x = split, y = gid_key, by.x = "name")

from_group <- rep(NA, nrow(split))
to_group <- rep(NA, nrow(split))
for (i in 1:nrow(split))
{
  fg_name <- split[i,2]
  tg_name <- split[i,3]
  if (!is.na(fg_name)) {
  fg_name_idx <- which(split$name == fg_name)
  from_group[i] <- split$gid[fg_name_idx]
  }
  if (!is.na(tg_name)) {
  tg_name_idx <- which(split$name == tg_name)
  to_group[i] <- split$gid[tg_name_idx]
  }
}
split <- cbind(split, from_group, to_group)

# Read in Sheet2 as split




split<-split%>%mutate(across(c("gid","from_group","to_group"),as.character),
)%>%filter(!is.na(gid))


# 2.2 Data processing  --------------------------------------------------------------------

grp1<-grp%>%mutate(across(c('total_grp_size','hydroyear',ends_with("count")),
                          as.numeric))

# Use the start date of hydro year to represent it
grp1$hydro_date<-as.Date(paste0(grp1$hydroyear-1, "-11-01"))

# Calculate the female proportion in adults
# and the juvenile proportion in all group members
# and the start hydro date of each group
grp1<-grp1%>%
  mutate(prop_female=`n_adult_females`/(`n_adult_males`+`n_adult_males`))%>%
  mutate(prop_juv=`n_immatures`/`total_grp_size`)%>%
  group_by(gid)%>%
  mutate(first_observed=min(hydro_date))%>%ungroup()


# Transform total count to enhance contrast -------------------------------
grp1$trans_total<-(rank(grp1$`total_grp_size`))^2

ecdf_vector <- ecdf(grp1$`total_grp_size`)
p<-c(ecdf_vector(25),ecdf_vector(50),ecdf_vector(75),ecdf_vector(100))
#p<-c(0.25, 0.5, 0.75, 1)
q_raw<-floor(quantile(grp1$`total_grp_size`,p))
q_trans<-floor(quantile(grp1$trans_total,p))

# Split lineage -----------------------------------------------------------
grp1<-grp1%>%
  mutate(lineage = case_when(
    grp_name %in% c("Hook's", "Weaver's","Linda's","Mica's","Narasha's","Laza's","Kelly's") ~ "H",
    grp_name == "Acacia's" ~ "merge",
    TRUE ~ "A"  # For all other cases
  ))


#Get day from group became impermanent
split <- split %>%
  dplyr::left_join(select(split, gid, impermanent_from_group=impermanent_date), by=c("from_group"="gid"))


# Getting the starting and ending information for a group's from and to group
split2<-left_join(split,
                  split%>%select(gid,first_observed_date)%>%
                    rename(from_first_observed=first_observed_date),
                  by=c("from_group"="gid"))%>%
  left_join(split%>%select(gid,first_observed_date)%>%
              rename(to_first_observed=first_observed_date),
            by=c("to_group"="gid"))%>%
  mutate(across(c("first_observed_date","cease_to_exist_date", "permanent_date", "impermanent_date", "from_first_observed", "impermanent_from_group"),as.Date))

# Manually set the level/order to make the fission fusion easy to visualize
levels2 = c("1.3","1",
            "1.11","1.1","1.12",
            "1.4","1.221","1.22","1.2221","1.222","1.2222","1.2",
            "1.21", "A", "1.211", "B",
            "2.22","2.2","2.21","2",
            "2.11","2.1",
            "2.12"
)

#Eliminate group years after group is impermanent 
grp2 <- grp1 %>%
  dplyr::left_join(select(split2, gid, impermanent_date), by="gid") %>%
  filter(impermanent_date>=hydro_date + years(1) | is.na(impermanent_date))

#Eliminate group years before group is permanent 
grp2 <- grp2 %>%
  dplyr::left_join(select(split2, gid, permanent_date), by="gid") %>%
  filter(permanent_date<=hydro_date | is.na(permanent_date))


#Get date group was dropped
dropdates <- grp1 %>%
  filter(`demography_comment`=="dropped group" | `demography_comment`=="forming and dropped group")
dropdates$group_dropped <- "dropped"

#Get start place of arrow (fission)
end_from_group <- grp2 %>%
  group_by(gid) %>%
  summarize(end_from_group = max(hydro_date)) %>%
  ungroup()

split2 <- split2 %>%
  dplyr::left_join(end_from_group, by=c("from_group"="gid"))

#Get end place of arrow (fission)
start <- grp2 %>%
  group_by(gid) %>%
  summarize(start = as.Date(min(hydro_date))) %>%
  ungroup()

split2 <- split2 %>%
  dplyr::left_join(start, by=c("gid"="gid"))

#Get start place of arrows (fusion)
end <- grp2 %>%
  group_by(gid) %>%
  summarize(end = as.Date(max(hydro_date))) %>%
  ungroup()

split2 <- split2 %>%
  dplyr::left_join(end, by=c("gid"="gid"))

#Get end place of arrow (fusion)
start_to_group <- grp2 %>%
  group_by(gid) %>%
  summarize(start_to_group = min(hydro_date)) %>%
  ungroup()

split2 <- split2 %>%
  dplyr::left_join(start_to_group, by=c("to_group"="gid"))


#Points for groups that were not permanent a full year (Alto's split and Laza's) (Check with Susan what to do about this)
manualpoints <- grp1 %>%
  filter(grp_name == "Alto's split" | grp_name == "Laza's" | grp_name == "Kelly's") %>%
  group_by(gid) %>%
  summarize(hydro_date = min(hydro_date)) %>%
  ungroup() %>%
  dplyr::left_join(grp1, by=c("gid", "hydro_date"))


#Arrows for groups that were not permanent a full year (Alto's split and Laza's) (Check with Susan what to do about this)
split2 <- split2 %>%
  mutate(end_from_group = fifelse(name == "Alto's split" | name == "Proton's", as.Date("1988-10-31"),
                                  fifelse(name == "Dotty's" | name == "Nyayo's", as.Date("1988-10-31") + years(1),
                                          fifelse(name == "Laza's", as.Date("2009-10-31"), end_from_group))))
split2 <- split2 %>%
  mutate(start = fifelse(name == "Alto's split", end_from_group + years(1),
                         fifelse(name == "Dotty's" | name == "Nyayo's", as.Date("1989-11-01") + years(2),
                                 fifelse(name == "Laza's", end_from_group + years(1),
                                         fifelse(name == "Kelly's", end_from_group + years(1), start)))))

split2 <- split2 %>%
  mutate(end = fifelse(name == "Laza's", end_from_group + years(1), end))

split2 <- split2 %>%
  mutate(start_to_group = fifelse(name == "Laza's", as.Date("2012-10-31"), start_to_group))


#Create position of group name labels (otherwise too close to groups that were never permanent)
split2 <- split2 %>%
  mutate(label_pos = fifelse(name=="Alto's split" | name=="Laza's"| name=="Kelly's", first_observed_date - (years(1)+months(9)), 
                             fifelse(name=="Nyayo's" | name=="Dotty's", first_observed_date + months(6), first_observed_date -months(9))))



# Create label for split arrow lineage ------------------------------------
split2 <- split2%>%mutate(lineage = case_when(
  name %in% c("Hook's", "Weaver's","Linda's","Mica's","Narasha's","Laza's","Kelly's") ~ "H",
  name == "Acacia's" ~ "merge",
  TRUE ~ "A"  # For all other cases
))


#Create position for drop point
dropdates <- dropdates %>%
  mutate(drop_point_pos = fifelse(grp_name=="Kelly's", hydro_date+months(4), hydro_date+years(1)+months(0)))

# 2.3 Figure --------------------------------------------------------------
# 2.3.1 Add fission arrow-------------------------------------------------------------------

t1 <- ggplot(grp2,
             mapping = aes(x=hydro_date,y=gid,group=gid))+
  geom_segment(data=split2%>%filter(lineage=="H"),
               aes(x=end_from_group, y=from_group,
                   xend=start, yend=gid),
               color="#B90E36",alpha=0.5,size = 2.8)+
  geom_segment(data=split2%>%filter(lineage=="A"),
               aes(x=end_from_group, y=from_group,
                   xend=start, yend=gid),
               color="#3573B9",alpha=0.5,size = 2.8)+
  scale_y_discrete(limits=levels2)+
  labs(x="Time", y=NULL)
t1
# 2.3.2 Add fusion arrow-------------------------------------------------------------------

t1_fus<-t1+
  geom_segment(data=split2%>%filter(lineage=="H"),
               aes(x=end, y=gid,
                   xend=start_to_group, yend=to_group),
               color="#B90E36",alpha=0.5,size = 2.8)+
  geom_segment(data=split2%>%filter(lineage=="A"),
               aes(x=end, y=gid,
                   xend=start_to_group, yend=to_group),
               color="#3573B9",alpha=0.5,size = 2.8)
t1_fus

# 2.3.3 Points for groups that are never permanent by size-------------------------------------------------------------------
t1_fus_manual<-t1_fus+
  new_scale_color()+
  geom_point(data=manualpoints,
             aes(x=hydro_date,y=gid,
                 color=lineage,#trans_total,
                 alpha=trans_total,
                 size=trans_total))
t1_fus_manual
# 2.3.4 Regular years by size ------------------------------------------------------------------
t1_fus_manual_reg<-t1_fus_manual+
  geom_point(aes(color=lineage,
                 alpha=trans_total,
                 size=trans_total))+
  labs(x="",y="gid",
       size=" Group size",
       alpha=" Group size")+
  guides(color= guide_legend(), 
         alpha= guide_legend())
t1_fus_manual_reg

# 2.3.5 Add group name text -----------------------------------------------
Group <- split2$name
gid <- split2$gid
hydro_date <- rep(NA, length(Group))
for (i in 1:length(Group))
{
  name <- Group[i]
  if (name == "Alto's split" | name == "Kelly's" | name == "Laza's") {
    idx <- which(manualpoints$grp_name == name)
    sub_year_dates <- as.character(manualpoints$hydro_date)
    hydro_date[i] <- sub_year_dates[idx]
  } else {
    data_sub <- subset(grp2, grp_name == name)
    full_year_dates <- sort(as.character(data_sub$hydro_date))
    hydro_date[i] <- full_year_dates[1]
  }
}
gnp1 <- as.data.frame(cbind(Group, gid, hydro_date))
gnp1$hydro_date <- as.Date(gnp1$hydro_date)
gnp1$year <- year(gnp1$hydro_date)
gnp1$month <- month(gnp1$hydro_date)
gnp1$day <- rep(1, 21)
gnp1$last_year <- gnp1$year - 1
gnp1$hydro_date <- ymd(paste(gnp1$last_year, gnp1$month, gnp1$day))

grp_name_positions <- gnp1[,c(1:3)]

grp_name_positions$hydro_date <- as.Date(grp_name_positions$hydro_date)
levels3 = c("1.3","1",
            "1.11","1.1","1.12",
            "1.4","1.221","1.22","1.2221","1.222","1.2222","1.2",
            "1.21", "1.211",
            "2.22","2.2","2.21","2",
            "2.11","2.1",
            "2.12"
)

grp_name_positions$gid <- factor(grp_name_positions$gid, levels = levels3)

t1_fus_manual_reg_name<-t1_fus_manual_reg+
  geom_text(data=grp_name_positions,
            aes(x=hydro_date, y=gid,label = Group), 
            hjust = 1, size=4.3)



# 2.3.6 change axis title, merge legend, change point scale ----------------------------
t2<-t1_fus_manual_reg_name+
  scale_size_continuous(range = c(0.8, 9),
                        breaks = q_trans,
                        labels = q_raw)
t2
# 2.3.7 Adjust color theme -----------------------------------------
t2_color<-t2+
  scale_color_manual(values = 
                       c("A" = "#3573B9", 
                         "H" = "#B90E36", 
                         "merge" = "#8891ef"))+
  scale_alpha_continuous(range=c(0.5,1),
                         breaks = q_trans,
                         labels = q_raw)+
  geom_point(aes(x=as.Date("2010-11-01"),y=17),colour="white", pch=1, size=2.8) +
  geom_point(aes(x=as.Date("2010-11-01"),y=13),colour="white", pch=1, size=1.9) +
  geom_point(aes(x=as.Date("1999-11-01"),y=13),colour="white", pch=1, size=1.9) +
  geom_point(aes(x=as.Date("1991-11-01"),y=12),colour="white", pch=1, size=2.3) +
  geom_point(aes(x=as.Date("2018-11-01"),y=11),colour="white", pch=1, size=2.1) +
  geom_point(aes(x=as.Date("1995-11-01"),y=22),colour="white", pch=1, size=2.5) +
  geom_point(aes(x=as.Date("1995-11-01"),y=18),colour="white", pch=1, size=2.9) +
  geom_point(aes(x=as.Date("2011-11-01"),y=5),colour="white", pch=1, size=2.9) +
  geom_point(aes(x=as.Date("1991-11-01"),y=1),colour="white", pch=1, size=2.9) +
  guides(color = "none") # Remove legend
# scale_color_continuous(low = "#CBE9D6", 
#                        high = "#005D67")
t2_color

# 2.3.8 Add drop marker ---------------------------------------------------
t2_drop<-t2_color+new_scale_color()+
  scale_color_manual(values = "black")+
  geom_point(data=dropdates,
             aes(x=drop_point_pos,y=gid,
                 color=group_dropped), 
             shape=8, size=2.5, alpha=0.8)+
  labs(x="",y="",color=NULL)

t2_drop



final_grp_size_figure<-t2_drop+
  theme_cowplot() +
  theme(
    legend.position = c(.005, 0.99),
    legend.title=element_text(size=15),
    legend.text=element_text(size=13),
    legend.justification = c("left", "top"),
    legend.box.just = "left",
    legend.margin = margin(0, 6, 6, 6),
    legend.spacing.y = unit(3, "pt")
  ) +
  theme(axis.title.y=element_blank(),
        axis.text.y=element_blank(), 
        axis.ticks.y=element_blank(),
        axis.line=element_blank(), axis.text.x = element_text(size = 15)) +
  scale_x_date(date_breaks = "7 years" , date_labels = "%Y")
final_grp_size_figure


### Figure 3: Activity budgets over time
## make color palette for activity
set.seed(1)

act_color_pal2 <- rev(c(hcl.colors(4+1, palette = "Greens")[1:4]))



monthly_data_activity <- read.csv("monthly_activity_diet_weather.csv", header = T)
monthly_data_activity$month_num <- monthly_data_activity$month

## remove NA months
monthly_data_activity <- subset(monthly_data_activity, adf_total_points_insight > 0)

monthly_feeding_summary <- monthly_data_activity %>%
  group_by(month_num) %>%
  summarise_at(vars(adf_feeding_percent), list(behavior_mean = mean))
monthly_feeding_summary$behavior <- rep("Feeding", 12)
monthly_walking_summary <- monthly_data_activity %>%
  group_by(month_num) %>%
  summarise_at(vars(adf_walking_percent), list(behavior_mean = mean))
monthly_walking_summary$behavior <- rep("Walking", 12)
monthly_resting_summary <- monthly_data_activity %>%
  group_by(month_num) %>%
  summarise_at(vars(adf_resting_percent), list(behavior_mean = mean))
monthly_resting_summary$behavior <- rep("Resting", 12)
monthly_social_summary <- monthly_data_activity %>%
  group_by(month_num) %>%
  summarise_at(vars(adf_social_percent), list(behavior_mean = mean))
monthly_social_summary$behavior <- rep("Socializing", 12)
monthly_activity_summary <- rbind(monthly_feeding_summary, monthly_walking_summary, monthly_resting_summary, monthly_social_summary)
monthly_activity_summary$behavior <- factor(monthly_activity_summary$behavior, levels = c("Feeding", "Walking", "Resting", "Socializing"))

month_num <- c(1:12)
month_name <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
name_key <- as.data.frame(cbind(month_num, month_name))
name_key$month_num <- as.integer(name_key$month_num)
name_key$month_name <- factor(name_key$month_name, levels = c("Nov", "Dec", "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct"))
monthly_activity_summary <- merge(x = monthly_activity_summary, y = name_key, by.x = "month_num")



monthly_activity_plot <- ggplot() + geom_col(data = monthly_activity_summary, aes(x = month_name, y = behavior_mean, fill = behavior)) + scale_fill_manual(limits = rev, values = rev(act_color_pal2), breaks = rev) + theme_classic() + labs(x = "Month", y = "Average percentage", fill = "Activity", title = "Monthly activity budget (1984-2023)", tag = "A") + theme(
  plot.title = element_text(hjust = 0.5), axis.text = element_text(size = 12), axis.title = element_text(size = 13), legend.text = element_text(size = 12), legend.title = element_text(size = 13),
  axis.ticks.length.x = unit(8, "pt")
) + scale_x_discrete(breaks = levels(monthly_activity_summary$month_name)[seq(1,12,2)])


yearly_data <- read.csv("hydroyear_grp_comp_activity_diet.csv", header = T)
yearly_data_activity <- subset(yearly_data, adf_num_samples_w_points_insight >= 200) ## remove group-years with low sampling effort


yearly_feeding_summary <- yearly_data_activity %>%
  group_by(hydroyear) %>%
  summarise_at(vars(adf_feeding_percent), list(behavior_mean = mean))
yearly_feeding_summary$behavior <- rep("Feeding", 40)
yearly_walking_summary <- yearly_data_activity %>%
  group_by(hydroyear) %>%
  summarise_at(vars(adf_walking_percent), list(behavior_mean = mean))
yearly_walking_summary$behavior <- rep("Walking", 40)
yearly_resting_summary <- yearly_data_activity %>%
  group_by(hydroyear) %>%
  summarise_at(vars(adf_resting_percent), list(behavior_mean = mean))
yearly_resting_summary$behavior <- rep("Resting", 40)
yearly_social_summary <- yearly_data_activity %>%
  group_by(hydroyear) %>%
  summarise_at(vars(adf_social_percent), list(behavior_mean = mean))
yearly_social_summary$behavior <- rep("Socializing", 40)
yearly_activity_summary <- rbind(yearly_feeding_summary, yearly_walking_summary, yearly_resting_summary, yearly_social_summary)
yearly_activity_summary$behavior <- factor(yearly_activity_summary$behavior, levels = c("Feeding", "Walking", "Resting", "Socializing"))


yearly_activity_plot <- ggplot() + geom_col(data = yearly_activity_summary, aes(x = hydroyear, y = behavior_mean, fill = behavior)) + scale_fill_manual(limits = rev, values = rev(act_color_pal2), breaks = rev) + theme_classic() + labs(x = "Hydrological year", y = "Average percentage", fill = "Activity", title = "Yearly activity budget (1984-2023)", tag = "B") + theme(
  plot.title = element_text(hjust = 0.5), axis.text = element_text(size = 12), axis.title = element_text(size = 13), legend.text = element_text(size = 12), legend.title = element_text(size = 13),
  axis.ticks.length.x = unit(8, "pt")
)


## group-month
grp_month_data <- read.csv("monthly_grp_comp_activity_diet.csv", header = T)
grp_month_data$day <- rep(1, nrow(grp_month_data))
grp_month_data$start_date <- ymd(paste(grp_month_data$year, grp_month_data$month, grp_month_data$day))


grp_month_data <- subset(grp_month_data, start_date >= "1999-11-01" & start_date <= "2009-10-01")
grp_month_activity_data <- grp_month_data
feeding <- grp_month_activity_data$adf_feeding_percent
walking <- grp_month_activity_data$adf_walking_percent
resting <- grp_month_activity_data$adf_resting_percent
social <- grp_month_activity_data$adf_social_percent
behavior_mean <- c(feeding, walking, resting, social)
behavior <- c(rep("Feeding", nrow(grp_month_activity_data)), rep("Walking", nrow(grp_month_activity_data)), rep("Resting", nrow(grp_month_activity_data)), rep("Socializing", nrow(grp_month_activity_data)))
grp_month_activity_plot_data <- rbind(grp_month_activity_data, grp_month_activity_data, grp_month_activity_data, grp_month_activity_data)
grp_month_activity_plot_data <- cbind(grp_month_activity_plot_data, behavior_mean, behavior)

grp_month_act_no_na <- subset(grp_month_activity_plot_data, adf_num_samples_w_points_insight >= 10)
month_year_feeding_summary <- grp_month_act_no_na %>%
  group_by(start_date) %>%
  summarise_at(vars(adf_feeding_percent), list(behavior_mean = mean))
month_year_feeding_summary$behavior <- rep("Feeding", 120)
month_year_feeding_summary$grp_name <- rep("Averaged", 120)
month_year_walking_summary <- grp_month_act_no_na %>%
  group_by(start_date) %>%
  summarise_at(vars(adf_walking_percent), list(behavior_mean = mean))
month_year_walking_summary$behavior <- rep("Walking", 120)
month_year_walking_summary$grp_name <- rep("Averaged", 120)
month_year_resting_summary <- grp_month_act_no_na %>%
  group_by(start_date) %>%
  summarise_at(vars(adf_resting_percent), list(behavior_mean = mean))
month_year_resting_summary$behavior <- rep("Resting", 120)
month_year_resting_summary$grp_name <- rep("Averaged", 120)
month_year_social_summary <- grp_month_act_no_na %>%
  group_by(start_date) %>%
  summarise_at(vars(adf_social_percent), list(behavior_mean = mean))
month_year_social_summary$behavior <- rep("Socializing", 120)
month_year_social_summary$grp_name <- rep("Averaged", 120)
month_year_summary <- rbind(month_year_resting_summary, month_year_walking_summary, month_year_feeding_summary, month_year_social_summary)

grp_month_activity_plot_data <- grp_month_act_no_na[,c(58,59,60,1)]
grp_month_activity_plot_data <- rbind(grp_month_activity_plot_data, month_year_summary)


grp_month_activity_plot_data$behavior <- factor(grp_month_activity_plot_data$behavior, levels = c("Feeding", "Walking", "Resting", "Socializing"))
grp_month_activity_plot_data$grp_name <- factor(grp_month_activity_plot_data$grp_name, levels = c("Linda's", "Nyayo's", "Omo's", "Viola's", "Weaver's", "Aggregated"))



grp_month_activity_plot <- ggplot() + geom_col(data = grp_month_activity_plot_data, aes(x = start_date, y = behavior_mean, fill = behavior), width = 31) + facet_grid(grp_name~.) + theme_classic() + scale_x_date(expand = c(0,0), date_breaks = "1 year", date_labels = "%b\n%Y", date_minor_breaks = "1 month") + scale_fill_manual(limits = rev, values = rev(act_color_pal2), breaks = rev) +
  labs(
    title = 'Monthly activity budget by group (2000-2009)',
    x = 'Month', y = 'Average percentage',
    color = 'Activity', fill = 'Activity',
    tag = 'C'
  )  +
  theme(
    plot.title = element_text(hjust = 0.5), 
    axis.title.x = element_blank(), axis.text = element_text(size = 12), axis.title = element_text(size = 13), legend.text = element_text(size = 12), legend.title = element_text(size = 13),
    axis.ticks.length.x = unit(8, "pt"),
  )

ggarrange(ggarrange(monthly_activity_plot + rremove("legend"), yearly_activity_plot + rremove("legend"), ncol = 2, nrow = 1), grp_month_activity_plot, nrow = 2, ncol = 1, heights = c(0.75, 1.5), common.legend = TRUE, legend = "right")


### Figure 4: Diet compositions

diet_color_pal <- rev(c(hcl.colors(5+1, palette = "Reds")[1:5], hcl.colors(4+1, palette = "Blues")[1:4]))




monthly_data_diet <- monthly_data[c(110:nrow(monthly_data)),]
monthly_data_diet <- monthly_data_diet[-224,] ## remove duplicate data for February 2004
monthly_data_diet <- monthly_data_diet[-432,] ## remove duplicate data for June 2021
monthly_data_diet <- subset(monthly_data_diet, num_feeding_points > 0)



monthly_other_summary <- monthly_data_diet %>%
  group_by(month) %>%
  summarise_at(vars(other_percent), list(food_mean = mean))
monthly_other_summary$food <- rep("Other", 12)
monthly_vachellia_summary <- monthly_data_diet %>%
  group_by(month) %>%
  summarise_at(vars(vachellia_seeds_percent), list(food_mean = mean))
monthly_vachellia_summary$food <- rep("Vachellia seeds", 12)
monthly_bases_summary <- monthly_data_diet %>%
  group_by(month) %>%
  summarise_at(vars(bases_heads_percent), list(food_mean = mean))
monthly_bases_summary$food <- rep("Grass blade bases and seed heads", 12)
monthly_corms_summary <- monthly_data_diet %>%
  group_by(month) %>%
  summarise_at(vars(corms_percent), list(food_mean = mean))
monthly_corms_summary$food <- rep("Grass corms", 12)
monthly_invert_summary <- monthly_data_diet %>%
  group_by(month) %>%
  summarise_at(vars(invertebrates_percent), list(food_mean = mean))
monthly_invert_summary$food <- rep("Invertebrates", 12)
monthly_flower_summary <- monthly_data_diet %>%
  group_by(month) %>%
  summarise_at(vars(flowers_percent), list(food_mean = mean))
monthly_flower_summary$food <- rep("Flowers", 12)
monthly_gum_summary <- monthly_data_diet %>%
  group_by(month) %>%
  summarise_at(vars(tree_gum_percent), list(food_mean = mean))
monthly_gum_summary$food <- rep("Tree gum", 12)
monthly_fruit_summary <- monthly_data_diet %>%
  group_by(month) %>%
  summarise_at(vars(fruits_percent), list(food_mean = mean))
monthly_fruit_summary$food <- rep("Fruits", 12)
monthly_blade_summary <- monthly_data_diet %>%
  group_by(month) %>%
  summarise_at(vars(grass_blades_percent), list(food_mean = mean))
monthly_blade_summary$food <- rep("Grass blades", 12)
monthly_diet_summary <- rbind(monthly_other_summary, monthly_vachellia_summary, monthly_bases_summary, monthly_corms_summary, monthly_invert_summary, monthly_flower_summary, monthly_gum_summary, monthly_fruit_summary, monthly_blade_summary)
monthly_diet_summary$food <- factor(monthly_diet_summary$food, levels = c("Other", "Vachellia seeds", "Grass blade bases and seed heads", "Grass corms", "Invertebrates", "Flowers", "Tree gum", "Fruits", "Grass blades"))

month <- c(1:12)
month_name <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
name_key <- as.data.frame(cbind(month, month_name))
name_key$month <- as.integer(name_key$month)
name_key$month_name <- factor(name_key$month_name, levels = c("Nov", "Dec", "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct"))
monthly_diet_summary <- merge(x = monthly_diet_summary, y = name_key, by.x = "month")


monthly_diet_plot <- ggplot() + geom_col(data = monthly_diet_summary, aes(x = month_name, y = food_mean, fill = food)) + scale_fill_manual(limits = rev, values = rev(diet_color_pal), breaks = rev) + theme_classic() + labs(x = "Month", y = "Average percentage", fill = "Food type", title = "Monthly diet composition (1986-2023)", tag = "A") + theme(
  plot.title = element_text(hjust = 0.5), axis.text = element_text(size = 12), axis.title = element_text(size = 13), legend.text = element_text(size = 12), legend.title = element_text(size = 13),
  axis.ticks.length.x = unit(8, "pt")
) + scale_x_discrete(breaks = levels(monthly_diet_summary$month_name)[seq(1,12,2)])



yearly_data_diet <- subset(yearly_data, num_feeding_points >= 1000 & hydroyear >= 1986) ## remove years with low sampling effort


yearly_other_summary <- yearly_data_diet %>%
  group_by(hydroyear) %>%
  summarise_at(vars(other_percent), list(food_mean = mean))
yearly_other_summary$food <- rep("Other", 38)
yearly_vachellia_summary <- yearly_data_diet %>%
  group_by(hydroyear) %>%
  summarise_at(vars(vachellia_seeds_percent), list(food_mean = mean))
yearly_vachellia_summary$food <- rep("Vachellia seeds", 38)
yearly_bases_summary <- yearly_data_diet %>%
  group_by(hydroyear) %>%
  summarise_at(vars(bases_heads_percent), list(food_mean = mean))
yearly_bases_summary$food <- rep("Grass blade bases and seed heads", 38)
yearly_corms_summary <- yearly_data_diet %>%
  group_by(hydroyear) %>%
  summarise_at(vars(corms_percent), list(food_mean = mean))
yearly_corms_summary$food <- rep("Grass corms", 38)
yearly_invert_summary <- yearly_data_diet %>%
  group_by(hydroyear) %>%
  summarise_at(vars(invertebrates_percent), list(food_mean = mean))
yearly_invert_summary$food <- rep("Invertebrates", 38)
yearly_flower_summary <- yearly_data_diet %>%
  group_by(hydroyear) %>%
  summarise_at(vars(flowers_percent), list(food_mean = mean))
yearly_flower_summary$food <- rep("Flowers", 38)
yearly_gum_summary <- yearly_data_diet %>%
  group_by(hydroyear) %>%
  summarise_at(vars(tree_gum_percent), list(food_mean = mean))
yearly_gum_summary$food <- rep("Tree gum", 38)
yearly_fruit_summary <- yearly_data_diet %>%
  group_by(hydroyear) %>%
  summarise_at(vars(fruits_percent), list(food_mean = mean))
yearly_fruit_summary$food <- rep("Fruits", 38)
yearly_blade_summary <- yearly_data_diet %>%
  group_by(hydroyear) %>%
  summarise_at(vars(grass_blades_percent), list(food_mean = mean))
yearly_blade_summary$food <- rep("Grass blades", 38)

yearly_diet_summary <- rbind(yearly_other_summary, yearly_vachellia_summary, yearly_bases_summary, yearly_corms_summary, yearly_invert_summary, yearly_flower_summary, yearly_gum_summary, yearly_fruit_summary, yearly_blade_summary)
yearly_diet_summary$food <- factor(yearly_diet_summary$food, levels = c("Other", "Vachellia seeds", "Grass blade bases and seed heads", "Grass corms", "Invertebrates", "Flowers", "Tree gum", "Fruits", "Grass blades"))


yearly_diet_plot <- ggplot() + geom_col(data = yearly_diet_summary, aes(x = hydroyear, y = food_mean, fill = food)) + scale_fill_manual(limits = rev, values = rev(diet_color_pal), breaks = rev) + theme_classic() + labs(x = "Hydrological year", y = "Average percentage", fill = "Food type", title = "Yearly diet composition (1986-2023)", tag = "B") + theme(
  plot.title = element_text(hjust = 0.5), axis.text = element_text(size = 12), axis.title = element_text(size = 13), legend.text = element_text(size = 12), legend.title = element_text(size = 13), axis.ticks.length.x = unit(8, "pt")
)


grp_month_diet_data <- grp_month_data
other <- grp_month_diet_data$other_percent
vachellia <- grp_month_diet_data$vachellia_seeds_percent
bases <- grp_month_diet_data$bases_heads_percent
corms <- grp_month_diet_data$corms_percent
invert <- grp_month_diet_data$invertebrates_percent
flower <- grp_month_diet_data$flowers_percent
gum <- grp_month_diet_data$tree_gum_percent
fruit <- grp_month_diet_data$fruits_percent
blade <- grp_month_diet_data$grass_blades_percent
food_mean <- c(other, vachellia, bases, corms, invert, flower, gum, fruit, blade)
food <- c(rep("Other", nrow(grp_month_diet_data)), rep("Vachellia seeds", nrow(grp_month_diet_data)), rep("Grass blade bases and seed heads", nrow(grp_month_diet_data)), rep("Grass corms", nrow(grp_month_diet_data)), rep("Invertebrates", nrow(grp_month_diet_data)), rep("Flowers", nrow(grp_month_diet_data)), rep("Tree gum", nrow(grp_month_diet_data)), rep("Fruits", nrow(grp_month_diet_data)), rep("Grass blades", nrow(grp_month_diet_data)))
grp_month_diet_plot_data <- rbind(grp_month_diet_data, grp_month_diet_data, grp_month_diet_data, grp_month_diet_data, grp_month_diet_data, grp_month_diet_data, grp_month_diet_data, grp_month_diet_data, grp_month_diet_data)
grp_month_diet_plot_data <- cbind(grp_month_diet_plot_data, food_mean, food)

grp_month_diet_no_na <- subset(grp_month_diet_plot_data, num_feeding_points > 75)
month_year_other_summary <- grp_month_diet_no_na %>%
  group_by(start_date) %>%
  summarise_at(vars(other_percent), list(food_mean = mean))
month_year_other_summary$food <- rep("Other", 120)
month_year_vachellia_summary <- grp_month_diet_no_na %>%
  group_by(start_date) %>%
  summarise_at(vars(vachellia_seeds_percent), list(food_mean = mean))
month_year_vachellia_summary$food <- rep("Vachellia seeds", 120)
month_year_bases_summary <- grp_month_diet_no_na %>%
  group_by(start_date) %>%
  summarise_at(vars(bases_heads_percent), list(food_mean = mean))
month_year_bases_summary$food <- rep("Grass blade bases and seed heads", 120)
month_year_corms_summary <- grp_month_diet_no_na %>%
  group_by(start_date) %>%
  summarise_at(vars(corms_percent), list(food_mean = mean))
month_year_corms_summary$food <- rep("Grass corms", 120)
month_year_invert_summary <- grp_month_diet_no_na %>%
  group_by(start_date) %>%
  summarise_at(vars(invertebrates_percent), list(food_mean = mean))
month_year_invert_summary$food <- rep("Invertebrates", 120)
month_year_flower_summary <- grp_month_diet_no_na %>%
  group_by(start_date) %>%
  summarise_at(vars(flowers_percent), list(food_mean = mean))
month_year_flower_summary$food <- rep("Flowers", 120)
month_year_gum_summary <- grp_month_diet_no_na %>%
  group_by(start_date) %>%
  summarise_at(vars(tree_gum_percent), list(food_mean = mean))
month_year_gum_summary$food <- rep("Tree gum", 120)
month_year_fruit_summary <- grp_month_diet_no_na %>%
  group_by(start_date) %>%
  summarise_at(vars(fruits_percent), list(food_mean = mean))
month_year_fruit_summary$food <- rep("Fruits", 120)
month_year_blade_summary <- grp_month_diet_no_na %>%
  group_by(start_date) %>%
  summarise_at(vars(grass_blades_percent), list(food_mean = mean))
month_year_blade_summary$food <- rep("Grass blades", 120)

month_year_summary_diet <- rbind(month_year_other_summary, month_year_vachellia_summary, month_year_bases_summary, month_year_corms_summary, month_year_invert_summary, month_year_flower_summary, month_year_gum_summary, month_year_fruit_summary, month_year_blade_summary)
month_year_summary_diet$grp_name <- rep("Aggregated", 1080)

grp_month_diet_plot_data <- grp_month_diet_no_na[,c(58,59,60,1)]
grp_month_diet_plot_data <- rbind(grp_month_diet_plot_data, month_year_summary_diet)
grp_month_diet_plot_data$food <- factor(grp_month_diet_plot_data$food, levels = c("Other", "Vachellia seeds", "Grass blade bases and seed heads", "Grass corms", "Invertebrates", "Flowers", "Tree gum", "Fruits", "Grass blades"))
grp_month_diet_plot_data$grp_name <- factor(grp_month_diet_plot_data$grp_name, levels = c("Linda's", "Nyayo's", "Omo's", "Viola's", "Weaver's", "Aggregated"))



grp_month_diet_plot2 <- ggplot() + geom_col(data = grp_month_diet_plot_data, aes(x = start_date, y = food_mean, fill = food), width = 31) + facet_grid(grp_name~.) + theme_classic() + scale_x_date(expand = c(0,0), date_breaks = "1 year", date_labels = "%b\n%Y", date_minor_breaks = "1 month") + scale_fill_manual(limits = rev, values = rev(diet_color_pal), breaks = rev, labels = c("Other", "Vachellia seeds", "Grass blade bases\nand seed heads", "Grass corms", "Invertebrates", "Flowers", "Tree gum", "Fruits", "Grass blades")) +
  labs(
    title = 'Monthly diet composition by group (2000-2009)',
    x = 'Month', y = 'Average percentage',
    color = 'Food type \n (high energy \n foods in reds, \n low energy \n foods in blues)', fill = 'Food type \n (high energy \n foods in reds, \n low energy \n foods in blues)',
    tag = 'C'
  )  +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.title.x = element_blank(), axis.text = element_text(size = 12), axis.title = element_text(size = 13), legend.text = element_text(size = 12), legend.title = element_text(size = 13),
    axis.ticks.length.x = unit(8, "pt"),
  )



ggarrange(ggarrange(monthly_diet_plot + rremove("legend"), yearly_diet_plot + rremove("legend"), ncol = 2, nrow = 1), grp_month_diet_plot, nrow = 2, ncol = 1, heights = c(0.75, 1.5), common.legend = TRUE, legend = "right")





