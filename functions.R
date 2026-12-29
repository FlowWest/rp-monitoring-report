library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(lubridate)
library(ggnewscale)
library(readxl)
library(janitor)
library(viridis)
library(here)
library(flextable)

# data sources----------------------------
aris_data <- read_excel("data-raw/Sacramento River ARIS Data_shared.xlsx",skip = 1) |> clean_names() |> 
  mutate(date = ymd(date)) |> 
  rename(size = size_estimate_in_50mm_increments_slot_sizes_if_between_50_100_then_recorded_as_50_if_between_100_150_then_recorded_as_100_etc) |> 
  mutate(fish_type = if_else(size <=150, "salmonid-sized", "larger fish")) 
hourly_flow_colusa <- read_csv(here("data-raw", "hourly_flow_colusa.csv"))
hourly_flow_HMC <- read_csv(here("data-raw", "hourly_discharge_HMC.csv"))
hourly_flow <- bind_rows(hourly_flow_colusa, hourly_flow_HMC) 
redbluff <- read_csv("data-raw/redbluffby_1798505504_530.csv") |> janitor::clean_names() |> filter(!is.na(brood_year))
redbluff_data <- redbluff |> mutate(date = lubridate::ymd(date)) |> filter(species!="Steelhead")

# temp_rdb <- read_csv(here("data-raw", "temp_rdb.csv"))
# temp_wlk <- read_csv(here("data-raw", "temp_wlk.csv"))
# daily_temp <- bind_rows(temp_rdb, temp_wlk) |> 
#   mutate(temp_c = (temp-32) *5/9)
# turb_rdb <- read_csv(here("data-raw", "hourly_turb_rdb.csv"))
turb_temp_meridian <- read_csv(here("data-raw", "Turbidity_Meridian_Hydrolab1_2026_Clean.csv"),
                               col_types = cols(
                                 datetime = col_datetime(format = "%m/%d/%Y %H:%M"),
                                 temp_c = col_number(),
                                 turbidity = col_number(),
                                 `Sonde HL4 Serial Number` = col_character(),
                                 sonde = col_character(),
                                 location = col_character()
                               )) |> 
  # need to modify these by 12 minutes to pull into the rest of the data
  mutate(datetime = datetime - lubridate::minutes(12))

# field sampling dates and wq data
hourly_flow_wide <- hourly_flow |> pivot_wider(names_from = "location", values_from = "flow_cfs")

dates <- aris_data |> 
  select(site, date) |> 
  mutate(datetime = ymd_hms(paste(date, "12:00:00"))) |> 
  left_join(hourly_flow_wide, by = "datetime") |> 
  left_join(turb_temp_meridian, by= "datetime") |> 
  mutate(flow_cfs = case_when(site %in% c("Wilsons Landing", "Indian Fishery") ~ HMC,
                              site %in% c("Willow Bend", "RJ Ranch", "Colusa Bend", "Rancho Caleta") ~ `USGS-11389500`)) |> 
  mutate(temp_c = as.numeric(temp_c)) |>  
  mutate(turbidity = as.numeric(turbidity)) |> 
  select(date, datetime, site, flow_cfs, temp_c, turbidity)  |> 
  distinct() 


# color palettes ------------------
site_palette <- c("Willow Bend" = "#091540",
                 "Wilsons Landing" = "#0582CA",
                 "Rancho Caleta" = "#a37774")

fish_palette <- c("salmonid-sized" = "turquoise",  
                  "larger fish" = "goldenrod")

theme_plots <- theme(axis.text = element_text(size = 11),
                     axis.title = element_text(size = 12),
                     strip.text = element_text(size = 13),
                     legend.text = element_text(size = 12),
                     legend.title = element_text(size = 13),
                     legend.position = "top")

# thresholds --------------
## need to modify these
side_channel_threshold = 3000
fp_threshold = 22000
temp_threshold = 22
turbidity_threshold = 50

# Plot code ----------------
## WQ plot -------------
plot_wq <- function(df, param, lab, threshold) {
  ggplot() + 
    geom_line(data = df, aes(x = datetime, y = {{param}}, color = location)) +
    scale_color_manual(values = c("gray65", "gray5"))+
    new_scale_color() + 
    geom_segment(data = dates, aes(x = datetime, y = -Inf, xend = datetime, yend = {{param}}, color = site), linetype = "dashed", linewidth = 1) + 
    geom_point(data = dates, aes(x = datetime, y = {{param}}, color = site), size = 2) + 
    geom_hline(yintercept = threshold, linetype = "dotted", linewidth = 0.8, color = "steelblue4") + 
    scale_color_manual(values = site_palette) + 
    labs(y = lab)+
    theme_bw()+
    theme_plots + 
    theme(axis.title.x = element_blank())+
    guides(color = guide_legend(nrow = 2, byrow = TRUE))
}

## Passage ----------------
hourly_fish_passage <- function(df) {
   df |> group_by(site, date, hour, subsample_time_start, fish_type) |> 
    reframe(subsample_total = sum(count)) |> 
    group_by(site, date, hour, fish_type) |> 
    reframe(avg_count = mean(subsample_total, na.rm = TRUE),
            n = n()) |> 
    mutate(hourly_count = avg_count / (n*10) * 60 )
}

plot_daily_fish_passage <- function(df) {
  dodge = position_dodge(width = 2, preserve = "single")
  
  df |> 
    group_by(site, date, hour, subsample_time_start, fish_type) |> 
    reframe(subsample_total = sum(count)) |> 
    group_by(site, date, hour, fish_type) |> 
    reframe(avg_count = mean(subsample_total, na.rm = TRUE),
            n = n()) |> 
    mutate(hourly_count = avg_count / (n*10) * 60 )|> 
    group_by(site, date, fish_type) |> 
    reframe(daily_count = mean(hourly_count)*24, 
            sd = sd(hourly_count)*24,
            n = n(),
            se = sd/sqrt(n)) |> 
    ggplot(aes(x = date, fill = fish_type)) +
    geom_col(aes(y=daily_count), position = dodge, width = 2) + 
    geom_errorbar((aes(ymin = daily_count-se, ymax = daily_count+se)), position = dodge, width = 0.5) + 
    facet_wrap(~site, nrow = 3)+
    scale_fill_manual(values = fish_palette) + 
    labs(title = "ARIS Daily Passage Estimate", y = "Daily Fish Passage", fill = "Fish size") + 
    theme_bw() +
    theme_plots + 
    theme(axis.title.x = element_blank())
}

plot_hourly_fish_passage <- function(df, rows) {
  df |> 
    group_by(site, date, hour, subsample_time_start, fish_type) |> 
    reframe(subsample_total = sum(count)) |> 
    group_by(site, date, hour, fish_type) |> 
    reframe(avg_count = mean(subsample_total, na.rm = TRUE),
            n = n()) |> 
    mutate(hourly_count = avg_count / (n*10) * 60 )|> 
    group_by(site, hour, fish_type) |> 
    reframe(avg_hourly = mean(hourly_count)) |> 
    ggplot() +
    geom_point(aes(hour, avg_hourly, color = fish_type)) + 
    geom_line(aes(hour, avg_hourly, color = fish_type)) + 
    facet_wrap(~site, nrow = rows)+
    scale_color_manual(values = fish_palette) + 
    labs(x = "Hour of day", y = "Hourly Fish Passage", color = "Fish size")+
    theme_bw() +
    theme_plots
}

## Size -----------------
plot_fish_size <- function(df){
  df |> 
    select(date, site, count, size) |> 
    uncount(weight = count)|> 
    ggplot() + 
    geom_histogram(aes(size, fill = site), binwidth = 50 , color = "#f7fff6") +
    geom_vline(xintercept = 175, linetype = "dashed", linewidth = 1) + 
    facet_wrap(~site, nrow = 3, scales = "free_y")+
    scale_fill_manual(values = site_palette) +
    labs(title = "Size Distribution", y = "Count", x = "Length (mm)") + 
    theme_bw() +
    theme_plots
}

## Behavior ---------------
plot_fish_behavior <- function(df){
  behavior <- df |> 
    select(site, date, obs_time, behavior, count, size, fish_type) |> 
    uncount(weight = count,.remove = FALSE) |> 
    mutate(milling = if_else(grepl("milling", behavior),1, 0),
           schooling = if_else(grepl("schooling", behavior), 1, 0),
           directional = if_else(grepl("directional", behavior), 1, 0),
           meandering = if_else(grepl("meandering", behavior), 1, 0)
    ) |> 
    select(site, date, obs_time, size, fish_type, milling, schooling, directional, meandering) |> 
    pivot_longer(cols = milling:meandering, names_to = "behavior", values_to = "behavior_count") 
  
    behavior |> 
    group_by(date, site, fish_type) |> 
    mutate(n = n()) |> 
    group_by(date, site, fish_type, behavior, n) |> 
    reframe(total_count = sum(behavior_count)) |> 
    mutate(prop_count = total_count/n) |> 
    mutate(fish_type = factor(fish_type, levels = c("salmonid-sized", "larger fish"))) |> 
    ggplot() + 
    geom_col(aes(date, total_count, fill = behavior)) + 
    facet_grid(fish_type~site, scales = "free_y") +
    labs(y = "Total Count") + 
    theme_bw()+
    theme_plots + 
    theme(axis.title.x = element_blank())+
    scale_fill_viridis(discrete = TRUE)
}

## Occupancy --------------
plot_occupancy_by_size <- function(df) {
  df |> 
    select(site, date, obs_time, hour, 
           view_seconds = estimated_time_spent_in_view_seconds, count, size, fish_type) |> 
    uncount(weight = count,.remove = TRUE) |> 
    mutate(fish_type = factor(fish_type, levels = c("salmonid-sized", "larger fish"))) |> 
    ggplot() +
    geom_boxplot(aes(factor(size), view_seconds)) + 
    geom_vline(xintercept = 3.5, linetype = "dashed", color = "magenta2")+
    facet_wrap(~site, nrow = 2, scales = "free_y") +
    labs(y = "Time in view (s)", x = "Size Group (mm)")+
    theme_bw()+
    theme_plots + 
    theme(axis.text.x = element_text(angle = 90))
}

plot_occupancy_by_hour <- function(df) {
  df |> 
    select(site, date, obs_time, hour, 
           view_seconds = estimated_time_spent_in_view_seconds, count, size, fish_type) |> 
    uncount(weight = count,.remove = TRUE) |> 
    mutate(fish_type = factor(fish_type, levels = c("salmonid-sized", "larger fish"))) |> 
    ggplot() + 
    geom_boxplot(aes(factor(hour), view_seconds)) + 
    facet_grid(fish_type~site, scales = "free_y") +
    labs(y = "Time in view (s)", x = "Hour of day")+
    theme_bw()+
    theme_plots
}
