library(tidyverse)
library(lubridate)

library(dplyr)
library(lubridate)

path_p1 <- "C:/Users/saram/Downloads/Fitabase Data 3.12.16-4.11.16"
path_p2 <- "C:/Users/saram/Downloads/Fitabase Data 4.12.16-5.12.16"

list.files(path_p1)  --to show full files name
list.files(path_p2)

load_and_stack <- function(filename) {
  f1 <- file.path(path_p1, filename)
  f2 <- file.path(path_p2, filename)
  
  bind_rows(
    read_csv(f1, col_types = cols(Id = col_character(), ActivityHour = col_character())),
    read_csv(f2, col_types = cols(Id = col_character(), ActivityHour = col_character()))
  ) %>%
    mutate(ActivityHour = mdy_hms(ActivityHour)) %>%
    distinct()
}
                         #stacking files 
hourly_calories <- load_and_stack("hourlyCalories_merged.csv")
hourly_steps <- load_and_stack("hourlySteps_merged.csv")
hourly_intensities <- load_and_stack("hourlyIntensities_merged.csv")

                           #checking duplicates
hourly_calories %>% count(Id, ActivityHour) %>% filter(n > 1)
hourly_steps %>% count(Id, ActivityHour) %>% filter(n > 1)
hourly_intensities %>% count(Id, ActivityHour) %>% filter(n > 1)

                          #joining all 3 by id, adding hour, date columns
hourly_combined <- hourly_calories %>%
  full_join(hourly_steps, by = c("Id", "ActivityHour")) %>%
  full_join(hourly_intensities, by = c("Id", "ActivityHour")) %>%
  mutate(
    date = as.Date(ActivityHour),
    hour = hour(ActivityHour),
    weekday = wday(ActivityHour, label = TRUE, abbr = FALSE)
  )
       
       #save file 
saveRDS(hourly_combined, "hourly_combined.rds")

  #Inspect structure, user count, and missing values
glimpse(hourly_combined)
n_distinct(hourly_combined$Id)
colSums(is.na(hourly_combined))

 #checking negative values and standardize column types

hourly_clean <- hourly_combined %>%
  mutate(
    Calories = if_else(Calories < 0, NA_real_, Calories),
    StepTotal = if_else(StepTotal < 0, NA_real_, StepTotal),
    TotalIntensity = if_else(TotalIntensity < 0, NA_real_, TotalIntensity),
    AverageIntensity = if_else(AverageIntensity < 0, NA_real_, AverageIntensity)
  ) %>%
  distinct(
    
  #Check for zero-calorie hours or extreme step spikes
    hourly_combined %>%
      filter(Calories <= 0 | StepTotal > 10000)
    
  #Min, median, max, and quartiles across numeric columns
    summary(hourly_combined %>% select(Calories, StepTotal, TotalIntensity, AverageIntensity))
    
    
   #Check total logged hours and active days per user
    user_coverage <- hourly_combined %>%
      group_by(Id) %>%
      summarise(
        logged_hours = n(),
        logged_days = n_distinct(date),
        first_date = min(date),
        last_date = max(date),
        .groups = "drop"
      ) %>%
      arrange(logged_hours)
    
    print(user_coverage, n = 40)
    
             #User's routine in weekdays vs weekends
    hour_daytype_summary <- hourly_combined %>%
      mutate(
        day_type = if_else(weekday %in% c("Saturday", "Sunday"), "Weekend", "Weekday")
      ) %>%
      group_by(day_type, hour) %>%
      summarise(
        n_obs = n(),
        mean_steps = mean(StepTotal, na.rm = TRUE),
        median_steps = median(StepTotal, na.rm = TRUE),
        mean_intensity = mean(TotalIntensity, na.rm = TRUE),
        mean_calories = mean(Calories, na.rm = TRUE),
        pct_zero_step_hrs = mean(StepTotal == 0, na.rm = TRUE) * 100,
        pct_active_hrs = mean(TotalIntensity > 0, na.rm = TRUE) * 100,
        .groups = "drop"
      )
    
    print(hour_daytype_summary, n = 48)
    
    # user's activity
    user_hourly_profiles <- hourly_combined %>%
      group_by(Id) %>%
      summarise(
        n_hours = n(),
        avg_steps_hr = mean(StepTotal, na.rm = TRUE),
        med_steps_hr = median(StepTotal, na.rm = TRUE),
        avg_calories_hr = mean(Calories, na.rm = TRUE),
        pct_zero_step = mean(StepTotal == 0, na.rm = TRUE) * 100,
        peak_hour = hour[which.max(StepTotal)],
        .groups = "drop"
      ) %>%
      arrange(desc(avg_steps_hr))
    
    print(user_hourly_profiles, n = 35)
    

    # Correlation between StepTotal, TotalIntensity, and Calories
    hourly_combined %>%
      select(StepTotal, TotalIntensity, AverageIntensity, Calories) %>%
      cor(use = "complete.obs") %>%
      round(3)
    
    # User-level peak hour & share of zero-step hours
    user_hourly_profiles <- hourly_patterns %>%
      group_by(Id) %>%
      summarise(
        n_hours = n(),
        avg_steps_hr = mean(StepTotal),
        med_steps_hr = median(StepTotal),
        avg_calories_hr = mean(Calories),
        pct_zero_step = mean(is_zero_step) * 100,
        peak_hour = hour[which.max(StepTotal)],
        .groups = "drop"
      ) %>%
      arrange(desc(avg_steps_hr))
    
    print(user_hourly_profiles, n = 35)
    
    # Compare Period 1 vs. Period 2 overall hourly averages
    hourly_patterns %>%
      group_by(period) %>%
      summarise(
        users = n_distinct(Id),
        hours_logged = n(),
        mean_steps = mean(StepTotal),
        median_steps = median(StepTotal),
        mean_intensity = mean(TotalIntensity),
        pct_zero_step_hrs = mean(is_zero_step) * 100,
        .groups = "drop"
      )
    # User-level peak hour & share of zero-step hours
    user_hourly_profiles <- hourly_combined %>%
      group_by(Id) %>%
      summarise(
        n_hours = n(),
        avg_steps_hr = mean(StepTotal),
        med_steps_hr = median(StepTotal),
        avg_calories_hr = mean(Calories),
        pct_zero_step = mean(is_zero_step) * 100,
        peak_hour = hour[which.max(StepTotal)],
        .groups = "drop"
      ) %>%
      arrange(desc(avg_steps_hr))
    
    print(user_hourly_profiles, n = 35)
    
    
    # Comparing Period 1 vs. Period 2 overall hourly averages from hourly patterns
    hourly_patterns <- hourly_combined %>%
      mutate(
        day_type = if_else(weekday %in% c("Saturday", "Sunday"), "Weekend", "Weekday"),
        period = if_else(
          as.Date(date) <= as.Date("2016-04-11"),
          "Period 1 (Mar 12-Apr 11)",
          "Period 2 (Apr 12-May 12)"
        ),
        is_zero_step = StepTotal == 0,
        is_active_hr = TotalIntensity > 0
      )
    
    hourly_patterns %>%
      group_by(period) %>%
      summarise(
        users = n_distinct(Id),
        hours_logged = n(),
        mean_steps = mean(StepTotal, na.rm = TRUE),
        median_steps = median(StepTotal, na.rm = TRUE),
        mean_intensity = mean(TotalIntensity, na.rm = TRUE),
        pct_zero_step_hrs = mean(is_zero_step, na.rm = TRUE) * 100,
        .groups = "drop"
      )
    
    
    # Consecutive daytime sedentary streaks (3+ zero-step hours in a row between 08:00 and 20:00)
    sedentary_bouts <- hourly_patterns %>%
      filter(hour >= 8, hour <= 20) %>%
      arrange(Id, date, hour) %>%
      group_by(Id, date) %>%
      mutate(
        is_zero = StepTotal == 0,
        bout_id = consecutive_id(is_zero)
      ) %>%
      group_by(Id, date, bout_id, is_zero) %>%
      summarise(streak_hours = n(), .groups = "drop") %>%
      filter(is_zero == TRUE, streak_hours >= 3) 
    
    sedentary_bouts %>%
      summarise(
        total_3plus_hr_bouts = n(),
        users_affected = n_distinct(Id),
        avg_bout_length_hrs = mean(streak_hours),
        max_bout_length_hrs = max(streak_hours)
      )
    
    # User timing archetypes (share of each user's total steps by time-of-day block)
    user_archetypes <- hourly_patterns %>%
      mutate(
        time_block = case_when(
          hour >= 5 & hour < 12  ~ "Morning (05 am-11 am)",
          hour >= 12 & hour < 17 ~ "Afternoon (12 pm-4 pm)",
          hour >= 17 & hour < 22 ~ "Evening (5 pm-9 pm)",
          TRUE                   ~ "Night (10 pm-04 am)"
        )
      ) %>%
      group_by(Id, time_block) %>%
      summarise(block_steps = sum(StepTotal, na.rm = TRUE), .groups = "drop_last") %>%
      mutate(pct_steps = round((block_steps / sum(block_steps)) * 100, 1)) %>%
      ungroup() %>%
      select(Id, time_block, pct_steps) %>%
      pivot_wider(names_from = time_block, values_from = pct_steps, values_fill = 0)
    
    print(user_archetypes, n = 35)
    
    # Non-step workout hours (high intensity/calories with minimal steps)
    non_step_workouts <- hourly_patterns %>%
      filter(StepTotal < 200, (TotalIntensity >= 20 | Calories >= 200)) %>%
      summarise(
        non_step_active_hrs = n(),
        users_with_non_step = n_distinct(Id),
        avg_calories = mean(Calories),
        avg_intensity = mean(TotalIntensity)
      )
    
    print(non_step_workouts)
    
            # Houlry Tables Visuals
    library(tidyverse)
    library(lubridate)
    
    # Shared palette and theme for consistent portfolio visuals
    pal_daytype <- c("Weekday" = "#2B5C8F", "Weekend" = "#E07A5F")
    pal_period  <- c("Period 1 (Mar 12-Apr 11)" = "#7A8B99", "Period 2 (Apr 12-May 12)" = "#1D7874")
    
    theme_portfolio <- function() {
      theme_minimal(base_size = 12) +
        theme(
          plot.title = element_text(face = "bold", size = 14),
          plot.subtitle = element_text(color = "grey35", size = 10.5),
          plot.caption = element_text(color = "grey50", size = 9),
          legend.position = "top",
          panel.grid.minor = element_blank()
        )
    }
    
    library(tidyverse)
    
    # Chart 1: Weekday vs. Weekend Mean Hourly Steps
    p_hourly_rhythm <- ggplot(
      hour_daytype_summary,
      aes(x = hour, y = mean_steps, color = day_type, group = day_type)
    ) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2.2) +
      scale_x_continuous(breaks = seq(0, 23, by = 2)) +
      scale_color_manual(values = c("Weekday" = "#2B5C8F", "Weekend" = "#E07A5F")) +
      labs(
        title = "Average Hourly Steps: Weekdays vs. Weekends",
        subtitle = "Weekdays peak at 12:00 and 18:00-19:00; weekends start slower and peak at 14:00",
        x = "Hour of Day (0-23)",
        y = "Mean Steps per Hour",
        color = "Day Type",
        caption = "Source: Fitabase Fitbit Dataset (n = 35 users, 46,008 logged hours)"
      ) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "top")
    
    print(p_hourly_rhythm)
    ggsave("hourly_weekday_vs_weekend.png", p_hourly_rhythm, width = 9, height = 5, dpi = 300)
    
    
    # Chart 2: Share of Zero-Step Hours Across the Day
    p_zero_step <- ggplot(
      hour_daytype_summary,
      aes(x = hour, y = pct_zero_step_hrs, fill = day_type)
    ) +
      geom_col(position = "dodge", alpha = 0.85) +
      scale_x_continuous(breaks = seq(0, 23, by = 2)) +
      scale_fill_manual(values = c("Weekday" = "#2B5C8F", "Weekend" = "#E07A5F")) +
      labs(
        title = "Percentage of Zero-Step Hours by Time of Day",
        subtitle = "Even during active daytime hours (09:00-19:00), 21%-37% of hours record 0 steps",
        x = "Hour of Day (0-23)",
        y = "Zero-Step Hours (%)",
        fill = "Day Type",
        caption = "Source: Fitabase Fitbit Dataset (Mar 12 - May 12, 2016)"
      ) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "top")
    
    print(p_zero_step)
    ggsave("hourly_zero_step_share.png", p_zero_step, width = 9, height = 5, dpi = 300)
    
    
    # Chart 3: Period 1 vs. Period 2 Hourly Curve
    p_period_shift <- hourly_patterns %>%
      group_by(period, hour) %>%
      summarise(mean_steps = mean(StepTotal, na.rm = TRUE), .groups = "drop") %>%
      ggplot(aes(x = hour, y = mean_steps, color = period, group = period)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2) +
      scale_x_continuous(breaks = seq(0, 23, by = 2)) +
      scale_color_manual(values = c("#008000", "#FFA500")) +
      labs(
        title = "Hourly Step Activity: Period 1 vs. Period 2",
        subtitle = "Average hourly movement increased across daytime and evening hours in April-May",
        x = "Hour of Day (0-23)",
        y = "Mean Steps per Hour",
        color = "Tracking Window"
      ) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "top")
    
    print(p_period_shift)
    ggsave("hourly_period_comparison.png", p_period_shift, width = 9, height = 5, dpi = 300)
    
    
    # 1. COHORT COVERAGE: Logged days per user across the 62-day window
    user_coverage_plot_df <- hourly_patterns %>%
      group_by(Id) %>%
      summarise(
        logged_hours = n(),
        logged_days = n_distinct(date),
        .groups = "drop"
      ) %>%
      arrange(logged_days, logged_hours) %>%
      mutate(user_rank = row_number())
    
    p1_coverage <- ggplot(user_coverage_plot_df, aes(x = reorder(Id, user_rank), y = logged_days)) +
      geom_col(fill = "#3D5A80", width = 0.78) +
      geom_hline(yintercept = 62, linetype = "dashed", color = "#E07A5F", linewidth = 0.8) +
      annotate(
        "text",
        x = 2, y = 63.8,
        label = "Full 62-day window (17 of 35 users)",
        hjust = 0, size = 3.3, color = "#E07A5F", fontface = "bold"
      ) +
      coord_flip() +
      scale_y_continuous(limits = c(0, 67), breaks = seq(0, 62, by = 10)) +
      labs(
        title = "Hourly Logging Coverage Across All 35 Users",
        subtitle = "Most users logged 49-62 days; a few logged 1 to 35 days across Mar 12 - May 12, 2016",
        x = "User ID (Ordered by Logged Days)",
        y = "Distinct Logged Days",
        caption = "Source: Fitabase Fitbit Dataset (46,008 total logged hours)"
      ) +
      theme_portfolio() +
      theme(axis.text.y = element_text(size = 8))
    
    print(p1_coverage)
    ggsave("01_hourly_user_coverage.png", p1_coverage, width = 8.5, height = 9, dpi = 300)
    
    
    # 2. DAYTIME RHYTHM: Mean vs. Median steps & bimodal weekday vs. weekend curve
    hour_daytype_summary <- hourly_patterns %>%
      group_by(day_type, hour) %>%
      summarise(
        n_obs = n(),
        mean_steps = mean(StepTotal, na.rm = TRUE),
        median_steps = median(StepTotal, na.rm = TRUE),
        mean_intensity = mean(TotalIntensity, na.rm = TRUE),
        mean_calories = mean(Calories, na.rm = TRUE),
        pct_zero_step_hrs = mean(is_zero_step, na.rm = TRUE) * 100,
        pct_active_hrs = mean(is_active_hr, na.rm = TRUE) * 100,
        .groups = "drop"
      )
    
    p2_rhythm <- ggplot(hour_daytype_summary, aes(x = hour, color = day_type, group = day_type)) +
      geom_line(aes(y = mean_steps, linetype = "Mean Steps"), linewidth = 1.2) +
      geom_point(aes(y = mean_steps), size = 2) +
      geom_line(aes(y = median_steps, linetype = "Median Steps"), linewidth = 1.0, alpha = 0.85) +
      scale_x_continuous(breaks = seq(0, 23, by = 2)) +
      scale_color_manual(values = pal_daytype) +
      scale_linetype_manual(values = c("Mean Steps" = "solid", "Median Steps" = "dashed")) +
      labs(
        title = "Hourly Step Rhythm: Weekday Bimodal Curve vs. Weekend Afternoon Peak",
        subtitle = "Weekdays peak at 12:00 (534) and 18:00 (598); weekends peak at 14:00 (601); means exceed medians",
        x = "Hour of Day (0-23)",
        y = "Steps per Hour",
        color = "Day Type",
        linetype = "Summary Metric",
        caption = "Source: Fitabase Fitbit Dataset (n = 35 users)"
      ) +
      theme_portfolio()
    
    print(p2_rhythm)
    ggsave("02_hourly_daytype_rhythm.png", p2_rhythm, width = 9.5, height = 5.5, dpi = 300)
    
    
    # 3. INACTIVITY / ZERO-STEP SHARE: Daytime lulls (21%-37%) & full-day zero-step share
    p3_zero_step <- ggplot(hour_daytype_summary, aes(x = hour, y = pct_zero_step_hrs, fill = day_type)) +
      geom_col(position = position_dodge(width = 0.8), width = 0.72, alpha = 0.9) +
      annotate(
        "rect",
        xmin = 8.5, xmax = 19.5, ymin = 0, ymax = Inf,
        alpha = 0.08, fill = "#008000", 
      ) +
      annotate(
        "text",
        x = 14, y = 92,
        label = "Core Daytime Window (09:00-19:00): ~21%-37% zero-step hours",
        size = 3.3, fontface = "italic", color = "#FFA500"
      ) +
      scale_x_continuous(breaks = seq(0, 23, by = 2)) +
      scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20)) +
      scale_fill_manual(values = pal_daytype) +
      labs(
        title = "Share of Zero-Step Hours Across the 24-Hour Day",
        subtitle = "Substantial inactive hours persist even during midday and evening movement windows",
        x = "Hour of Day (0-23)",
        y = "Zero-Step Hours (%)",
        fill = "Day Type",
        caption = "Source: Fitabase Fitbit Dataset (46,008 logged hours)"
      ) +
      theme_portfolio()
    
    print(p3_zero_step)
    ggsave("03_hourly_zero_step_lulls.png", p3_zero_step, width = 9.5, height = 5.5, dpi = 300)
