## ========================= Load Required Packages ============================

source("set_up.R", echo = FALSE)

## ============================== Load Data ====================================

df <- read_csv("data/raw/activities.csv")

df_clean <- df |> 
  select(`Activity ID`, `Activity Date`, `Activity Name`, `Activity Type`,
         `Activity Description`, `Elapsed Time...6`, `Distance...7`,
         `Max Heart Rate...8`, `Relative Effort...9`, `Activity Private Note`,
         `Activity Gear`, `Filename`, `Average Speed`, `Elevation Gain`,
         `Average Heart Rate`, `Calories`, `Grade Adjusted Distance`,
         `Dirt Distance`) |> 
  rename(
    "id" = `Activity ID`,
    "date" = `Activity Date`,
    "name" = `Activity Name`,
    "type" = `Activity Type`,
    "description" = `Activity Description`,
    "elapsed_time" = `Elapsed Time...6`,
    "distance" = `Distance...7`,
    "max_hr" = `Max Heart Rate...8`,
    "relative_effort" = `Relative Effort...9`,
    "note" = `Activity Private Note`,
    "gear" = `Activity Gear`,
    "filename" = `Filename`,
    "average_speed" = `Average Speed`,
    "elevation_gain" = `Elevation Gain`,
    "average_hr" = `Average Heart Rate`,
    "calories" = `Calories`,
    "grade_adjusted_distance" = `Grade Adjusted Distance`,
    "dirt_distance" = `Dirt Distance`
    ) |> 
  mutate(
    date = as.POSIXct(date, format = "%b %d, %Y"),
    distance = distance * 0.621371,  ## Convert to miles
    average_speed = average_speed * 2.23694,  ## Convert to miles/hr
    elevation_gain = elevation_gain * 3.28084,  ## Convert to feet
    filename = gsub(".gz", "", filename)
  ) |> 
  filter(type == "Run")


## ============================= Plot All Routes ===============================

read_FIT_files_df <- df_clean |> 
  filter(!is.na(filename)) |> 
  filter(date > as.POSIXct("2025-01-01")) |> 
  mutate(filename = paste0("data/raw/", filename)) |> 
  filter(id != 15971335080)

activities <- data.frame(
  timestamp = c(),
  position_lat = c(),
  position_long = c(),
  distance = c(),
  heart_rate = c(),
  speed = c()
)

for (i in 1:nrow(read_FIT_files_df)) {
  
  print(i)
  
  activity_number = as.character(i)
  
  temp_file <- FITfileR::readFitFile(read_FIT_files_df$filename[i])
  
  temp_id <- FITfileR::getMessagesByType(temp_file, message_type = "file_id")
  
  temp_df <- FITfileR::records(temp_file)
  
  software <- temp_id$manufacturer[1]
  
  if (software == "coros") {
    
    temp_df <- data.frame(temp_df[3])
    
    temp_df <- temp_df |> 
      rename_with(~ str_remove(., "record_3."))
    
    if (!is.null(temp_df$position_lat)) {
      temp_df <- temp_df |> 
        select(c("timestamp", "position_lat", "position_long", "distance",
                 "heart_rate", "speed")) |> 
        mutate(activity = activity_number)
      
      activities <- rbind(activities, temp_df)
      
    }
  } else {
    if (class(temp_df)[1] == "list") {
      
      temp_df <- data.frame(temp_df[1])
      
      temp_df <- temp_df |> 
        rename_with(~ str_remove(., "record_1."))
      
      if (!is.null(temp_df$position_lat)) {
        temp_df <- temp_df |> 
          select(c("timestamp", "position_lat", "position_long", "distance",
                   "heart_rate", "speed")) |> 
          mutate(activity = activity_number)
        
        activities <- rbind(activities, temp_df)
      }
    } else {
      if (!is.null(temp_df$position_lat)) {
        temp_df <- temp_df |> 
          select(c("timestamp", "position_lat", "position_long", "distance",
                   "heart_rate", "speed")) |> 
          mutate(activity = activity_number)
        
        activities <- rbind(activities, temp_df)
      }
    }
  }
}

activities |> 
  filter(position_lat < 178) |> 
  filter(speed > 2) |> 
  ggplot(aes(position_long, position_lat, group = activity)) +
  geom_path(color = "#FC5200",
            linewidth = 0.35) +
  facet_wrap(. ~ activity,
             scales = "free",
             ncol = 10
             ) +
  coord_cartesian() +
  labs(
    title = "ROUTES",
    subtitle = "Trace of all GPS-tracked runs"
  ) +
  theme_void() +
  theme(
    strip.text = element_blank(),
    panel.background = element_rect(fill = "white",
                                    color = "white"),
    plot.background = element_rect(color = NA,
                                   fill = "white"),
    plot.title = element_text(family = FONT_FAMILY,
                              face = "bold",
                              color = "#FC5200",
                              size = 12,
                              margin = margin(b = 3)),
    plot.subtitle = element_text(family = FONT_FAMILY,
                                 size = 9,
                                 margin = margin(b = 9))
  )

ggsave(
  filename = "output/routes.png",
  dpi = 1000,
  height = 3.5,
  width = 2.5,
  units = "in"
)

  
## ============================== Pace vs. Time ================================

HIGHLIGHT_COLOR <- "blue"

df_clean |> 
  filter(date > as.POSIXct("2025-01-01")) |> 
  mutate(pace = 60/average_speed) |> 
  filter(pace < 10) |> 
  ggplot(aes(date, pace)) +
  geom_smooth(se = F,
              linewidth = 1,
              color = HIGHLIGHT_COLOR) +
  geom_point(color = HIGHLIGHT_COLOR,
             size = 1.75,
             alpha = 0.5) +
  scale_y_reverse(limits = c(4,10),
                  breaks = seq(4,10,1),
                  labels = c(paste0(seq(4,10,1), ":00")),
                  expand = c(0,0)) +
  scale_x_date(date_breaks = "1 month",
               date_labels = "%b",
               expand = c(0,5)) +
  labs(title = "PACE",
       subtitle = "Average pace per run, minutes per mile") +
  theme_void() +
  theme1 +
  theme(
    plot.title = element_text(color = HIGHLIGHT_COLOR)
  )

ggsave(
  filename = "output/pace_vs_time.png",
  dpi = 1000,
  height = 3,
  width = 3.5,
  units = "in"
)


## =============================== HR vs. Time =================================

HIGHLIGHT_COLOR <- "red"

df_clean |> 
  filter(date > as.POSIXct("2025-01-01")) |> 
  mutate(pace = 60/average_speed) |> 
  filter(pace < 10) |> 
  ggplot(aes(date, average_hr)) +
  geom_point(color = HIGHLIGHT_COLOR,
             size = 1.75,
             alpha = 0.5) +
  scale_x_date(date_breaks = "1 month",
               date_labels = "%b",
               expand = c(0,5)) +
  scale_y_continuous(limits = c(140, 200),
                     breaks = seq(140,200,10),
                     expand = c(0,0)) +
  geom_smooth(se = F,
              color = HIGHLIGHT_COLOR) +
  labs(
    title = "HEART RATE",
    subtitle = "Average heart rate per run, beats per minute"
  ) +
  theme_void() +
  theme1 +
  theme(
    plot.title = element_text(color = HIGHLIGHT_COLOR)
  )

ggsave(
  filename = "output/hr_vs_time.png",
  dpi = 1000,
  height = 3,
  width = 3.5,
  units = "in"
)


## ======================== Plot Days Run Heat Map =============================

days_run <- df_clean |> 
  filter(date > as.POSIXct("2025-01-01")) |> 
  group_by(date) |> 
  summarize(distance = sum(distance)) |> 
  mutate(date = as.Date(date))

days_of_year <- seq(ymd("2025-01-01"), ymd("2025-12-31"), by = "day")

row_number <- c()
column_number <- c()

for (i in seq(1, 52, 1)){
  for (j in seq(1, 7, 1)){
    row_number <- c(row_number, j)
    column_number <- c(column_number, i)
  }
}

row_number <- c(row_number, 1, 2, 3)
column_number <- c(column_number, 53, 53, 53)

for (i in 1:2) {
  row_number <- row_number[-1]
  column_number <- column_number[-1]
}

year_2025 <- data.frame(day = days_of_year,
                        row = row_number,
                        col = column_number)
year_2025 <- year_2025 |> 
  mutate(didRun = case_when(
    day %in% days_run$date ~ T,
    .default = F))

combined_year_2025 <- left_join(year_2025, days_run, by = c("day" = "date"))

combined_year_2025 |> 
  ggplot() +
  geom_tile(aes(x = col, y = row, fill = didRun, alpha = distance),
            width = 0.8,
            height = 0.8,
            color = NA,
            show.legend = FALSE) +
  scale_fill_manual(values = c("grey80", "#146910")) +
  scale_alpha_continuous(range = c(0.6, 1)) +
  coord_fixed() +
  scale_x_continuous(expand = c(0, 0),
                     breaks = c(1, 5, 9,14, 18, 22, 27, 31, 35, 40, 44, 48),
                     labels = month.abb,
                     sec.axis = dup_axis()) +
  scale_y_reverse(breaks = c(1, 2, 3, 4, 5, 6, 7),
                  labels = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")) +
  labs(title = "DAILY RUNNING HEATMAP",
       subtitle = "Color intensity correlates to distance run") +
  theme_void() +
  theme(
    axis.text.y = element_text(family = FONT_FAMILY,
                               color = "black",
                               size = 8,
                               margin = margin(r = 2),
                               hjust = 1),
    axis.text.x.bottom = element_blank(),
    axis.text.x.top = element_text(family = FONT_FAMILY,
                                   color = "black",
                                   size = 8,
                                   hjust = 0,
                                   angle = 90),
    plot.background = element_rect(fill = "white",
                                   color = NA),
    plot.margin = unit(c(5,10,5,5), "pt"),
    plot.title = element_text(family = FONT_FAMILY,
                              face = "bold",
                              color = "#146910",
                              size = 12),
    plot.subtitle = element_text(family = FONT_FAMILY,
                                 size = 9,
                                 margin = margin(t = 3, b = 5))
  )

ggsave(
  filename = "output/heatmap.png",
  dpi = 1000,
  height = 2,
  width = 7.5,
  units = "in"
)


## ========================== Plot Weekly Mileage ==============================

HIGHLIGHT_COLOR <- "#0d3954"

weekly_mileage <- df_clean |> 
  filter(date > as.POSIXct("2025-01-01")) |> 
  mutate(week_start = floor_date(date, unit = "week", week_start = getOption("lubridate.week.start", 1))) |> 
  group_by(week_start) |> 
  summarize(weekly_distance = sum(distance))

avg_weekly_mileage <- sum(weekly_mileage$weekly_distance)/nrow(weekly_mileage)

weekly_mileage |> 
  ggplot(aes(week_start, weekly_distance)) +
  geom_col(fill = HIGHLIGHT_COLOR) +
  scale_y_continuous(limits = c(0, 50),
                     expand = c(0,0)) +
  scale_x_date(date_breaks = "1 month",
               date_labels = "%b",
               expand = c(0,5)) +
  geom_hline(yintercept = avg_weekly_mileage,
             linetype = "dashed",
             color = "red") +
  labs(
    title = "WEEKLY MILEAGE",
    subtitle = "Total distance run per week, miles"
  ) +
  theme_void() +
  theme1 +
  theme(
    plot.title = element_text(color = HIGHLIGHT_COLOR)
  )

ggsave(
  filename = "output/weekly-mileage.png",
  dpi = 1000,
  height = 2,
  width = 7.5,
  units = "in"
)