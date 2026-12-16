p1_dir <-"C:/Users/saram/Downloads/Fitabase Data 3.12.16-4.11.16"
p2_dir <-"C:/Users/saram/Downloads/Fitabase Data 4.12.16-5.12.16"

# joining daily activity in both date windows
daily_p1<- read_csv(file.path(p1_dir,"dailyActivity_merged.csv"),show_col_types=FALSE) %>%
  mutate(
    Id = as.character(Id),
    activity_date = mdy(ActivityDate),
    source_period = "period 1 (Mar 12_ Apr 11)"
  )
daily_p2<- read_csv(file.path(p2_dir,"dailyActivity_merged.csv"),show_col_types=FALSE) %>%
  mutate(
    Id = as.character(Id),
    activity_date = mdy(ActivityDate),
    source_period = "period 2 (Apr 12_ May 12"
  ) 
Daily_combined <- bind_rows(daily_p1,daily_p2)
nrow(Daily_combined)
n_distinct(Daily_combined$Id)
 
# Checking Date in Rows & per source
range(Daily_combined$activity_date, na.rm= TRUE)
Daily_combined %>%
count(source_period, name = "rows")

# Check for duplicates (Id, activity_date) 
Daily_combined %>%
  count(Id, activity_date, name = "n_rows") %>%
  filter(n_rows > 1) %>%
  arrange(desc(n_rows), Id, activity_date)

# Inspect any users appearing on 2016-04-12 (boundary date)
Daily_combined %>%
  filter(activity_date == as.Date("2016-04-12")) %>%
  select(Id, activity_date, source_period, TotalSteps, Calories) %>%
  arrange(Id, source_period) 


# Daily user coverage summary (days logged per user)
daly_user_coverage <- Daily_combined %>%
  group_by(Id) %>%
  summarise(
    days_logged = n_distinct(activity_date),
    total_rows = n(),
    first_date = min(activity_date, na.rm = TRUE),
    last_date = max(activity_date, na.rm = TRUE),
    periods_present = n_distinct(source_period),
    .groups = "drop"
  ) %>%
  arrange(desc(days_logged))

summary(daily_user_coverage$days_logged)

#cleaning duplicates of period 2
daily_clean <- Daily_combined %>%
  mutate(period_priority = if_else(str_detect(source_period, "period 2|Period 2"), 2L, 1L)) %>%
  arrange(Id, activity_date, desc(period_priority)) %>%
  distinct(Id, activity_date, .keep_all = TRUE) %>%
  select(-period_priority)
 
nrow(daily_clean) # Expected: 1373


stack_csv <- function(filename) {
  bind_rows(
    read_csv(file.path(path_p1, filename), col_types = cols(.default = col_character())),
    read_csv(file.path(path_p2, filename), col_types = cols(.default = col_character()))
  ) %>%
    distinct()
}

# Helper to stack a CSV across both folders
stack_csv <- function(filename) {
  bind_rows(
    read_csv(file.path(path_p1, filename), col_types = cols(.default = col_character())),
    read_csv(file.path(path_p2, filename), col_types = cols(.default = col_character()))
  ) %>%
    distinct()
}

#  Daily Activity (both periods)
path_p1 <- p1_dir
path_p2 <- p2_dir
daily_base <- stack_csv("dailyActivity_merged.csv") %>%
  mutate(
    Date = mdy(ActivityDate),
    across(c(TotalSteps, TotalDistance, TrackerDistance, LoggedActivitiesDistance,
             VeryActiveDistance, ModeratelyActiveDistance, LightActiveDistance,
             SedentaryActiveDistance, VeryActiveMinutes, FairlyActiveMinutes,
             LightlyActiveMinutes, SedentaryMinutes, Calories), as.numeric)
  ) %>%
  select(-ActivityDate) %>%
  distinct(Id, Date, .keep_all = TRUE)

# Sleep Day (Period 2 only)
sleep_daily <- read_csv(
  file.path(path_p2, "sleepDay_merged.csv"),
  col_types = cols(.default = col_character())

) %>%
  mutate(
    Date = as.Date(mdy_hms(SleepDay)),
    across(c(TotalSleepRecords, TotalMinutesAsleep, TotalTimeInBed), as.numeric)
  ) %>%
  select(-SleepDay) %>%
  distinct(Id, Date, .keep_all = TRUE)

# Weight Log Info (both periods -> 1 row per Id + Date)

stack_csv <- function(filename) {
  bind_rows(
    read_csv(file.path(path_p1, filename), col_types = cols(.default = col_character()), show_col_types = FALSE),
    read_csv(file.path(path_p2, filename), col_types = cols(.default = col_character()), show_col_types = FALSE)
  ) %>%
    distinct()
}

weight_daily <- stack_csv("weightLogInfo_merged.csv") %>%
  mutate(
    Date = as.Date(mdy_hms(Date)),
    across(c(WeightKg, WeightPounds, Fat, BMI), as.numeric),
    IsManualReport = as.logical(IsManualReport)
  ) %>%
  group_by(Id, Date) %>%
  summarise(
    weight_kg = mean(WeightKg, na.rm = TRUE),
    bmi = mean(BMI, na.rm = TRUE),
    fat_pct = mean(Fat, na.rm = TRUE),
    is_manual_weight = first(IsManualReport),
    .groups = "drop"
  )

#  Heart Rate Seconds -> Daily summary metrics
hr_daily <- stack_csv("heartrate_seconds_merged.csv") %>%
  mutate(
    Date = as.Date(mdy_hms(Time)),
    Value = as.numeric(Value)
  ) %>%
  group_by(Id, Date) %>%
  summarise(
    hr_readings = n(),
    avg_hr = mean(Value, na.rm = TRUE),
    min_hr = min(Value, na.rm = TRUE),
    max_hr = max(Value, na.rm = TRUE),
    sd_hr  = sd(Value, na.rm = TRUE),
    .groups = "drop"
  )

# Minute METs Narrow -> Daily MET totals & high-effort minutes
mets_daily <- stack_csv("minuteMETsNarrow_merged.csv") %>%
  mutate(
    Date = as.Date(mdy_hms(ActivityMinute)),
    METs = as.numeric(METs) / 10  # Fitabase stores METs * 10
  ) %>%
  group_by(Id, Date) %>%
  summarise(
    total_mets = sum(METs, na.rm = TRUE),
    avg_mets = mean(METs, na.rm = TRUE),
    vigorous_mets_mins = sum(METs >= 6.0, na.rm = TRUE), # >= 6 METs = vigorous
    .groups = "drop"
  )

# Left-join everything onto daily_base (keeps 1 row per Id + Date)

if ("activity_date" %in% names(daily_clean) && !"Date" %in% names(daily_clean)) {
  daily_clean <- daily_clean %>%
    rename(Date = activity_date)
}
daily_master <- daily_clean %>%
  left_join(sleep_daily, by = c("Id", "Date")) %>%
  left_join(weight_daily, by = c("Id", "Date")) %>%
  left_join(hr_daily, by = c("Id", "Date")) %>%
  left_join(mets_daily, by = c("Id", "Date")) %>%
  mutate(
    weekday = wday(Date, label = TRUE, abbr = FALSE),
    day_type = if_else(weekday %in% c("Saturday", "Sunday"), "Weekend", "Weekday"),
    total_active_mins = VeryActiveMinutes + FairlyActiveMinutes + LightlyActiveMinutes,
    sleep_efficiency = round((TotalMinutesAsleep / TotalTimeInBed) * 100, 1)
  )
  saveRDS(daily_master, "daily_master.rds")
  
 # checking nulls
  daily_master <- daily_master %>%
    mutate(
      across(
        where(is.numeric),
        ~ if_else(is.nan(.x) | is.infinite(.x), NA_real_, .x)
      )
    )
  
  # Confirm zero NaN or Inf values remain
  daily_master %>%
    summarise(
      across(
        where(is.numeric),
        ~ sum(is.nan(.x) | is.infinite(.x))
      )
    )
  
  #
  daily_master %>%
    summarise(
      total_rows = n(),
      sleep_days = sum(!is.na(TotalMinutesAsleep)),
      weight_days = sum(!is.na(weight_kg)),
      fat_days = sum(!is.na(fat_pct)),
      hr_days = sum(!is.na(avg_hr)),
      mets_days = sum(!is.na(total_mets)) 
    )
  
  daily_master %>%
    filter(is.na(total_mets)) %>%
    count(source_period, TotalSteps == 0)
  
  daily_master %>%
     filter(is.na(total_mets), TotalSteps > 0) %>%
     select(Id, Date, source_period, TotalSteps, Calories, VeryActiveMinutes, SedentaryMinutes)
  
     #checking ranges validation
      daily_master %>%
       summarise(
        min_steps = min(TotalSteps, na.rm = TRUE),
        max_steps = max(TotalSteps, na.rm = TRUE),
        min_calories = min(Calories, na.rm = TRUE),
        max_calories = max(Calories, na.rm = TRUE),
        min_sleep_mins = min(TotalMinutesAsleep, na.rm = TRUE),
        max_sleep_mins = max(TotalMinutesAsleep, na.rm = TRUE),
        max_sleep_eff = max(sleep_efficiency, na.rm = TRUE),
        min_hr = min(min_hr, na.rm = TRUE),
        max_hr = max(max_hr, na.rm = TRUE),
        min_weight_kg = min(weight_kg, na.rm = TRUE),
        max_weight_kg = max(weight_kg, na.rm = TRUE)
        )
      
      # extreme or unusual rows for inspection 
      daily_master %>%
        mutate(
          low_hr_coverage = !is.na(hr_readings) & hr_readings < 60,
          unusual_sleep_eff = !is.na(sleep_efficiency) & sleep_efficiency > 100
        )
      
      # View the 4 columns that were hidden on the right
      daily_master %>%
        summarise(
          min_hr = min(min_hr, na.rm = TRUE),
          max_hr = max(max_hr, na.rm = TRUE),
          min_weight_kg = min(weight_kg, na.rm = TRUE),
          max_weight_kg = max(weight_kg, na.rm = TRUE)
        )
      
      # how many rows were flagged TRUE vs FALSE
      daily_master %>%
        count(low_hr_coverage, unusual_sleep_eff)
      
      # Overall activity & sedentary summary across all 1,373 days
      daily_master %>%
        summarise(
          avg_steps = mean(TotalSteps, na.rm = TRUE),
          median_steps = median(TotalSteps, na.rm = TRUE),
          avg_calories = mean(Calories, na.rm = TRUE),
          avg_sedentary_mins = mean(SedentaryMinutes, na.rm = TRUE),
          avg_very_active_mins = mean(VeryActiveMinutes, na.rm = TRUE),
          zero_step_days = sum(TotalSteps == 0, na.rm = TRUE)
        )
      
     #Analysis
      
      # 1. Weekday vs. Weekend into its own summary table
      day_type_summary <- daily_master %>%
        group_by(day_type) %>%
        summarise(
          days = n(),
          avg_steps = round(mean(TotalSteps, na.rm = TRUE), 0),
          median_steps = round(median(TotalSteps, na.rm = TRUE), 0),
          avg_calories = round(mean(Calories, na.rm = TRUE), 0),
          avg_sedentary_hrs = round(mean(SedentaryMinutes, na.rm = TRUE) / 60, 2),
          avg_sleep_hrs = round(mean(TotalMinutesAsleep, na.rm = TRUE) / 60, 2)
        )
      day_type_summary
      
      # 2. Mon–Sun breakdown into its own summary table (ordered Mon -> Sun)
      day_of_week_summary <- daily_master %>%
        mutate(
          day_of_week = wday(Date, label = TRUE, abbr = FALSE, week_start = 1)
        ) %>%
        group_by(day_of_week, day_type) %>%
        summarise(
          days = n(),
          avg_steps = round(mean(TotalSteps, na.rm = TRUE), 0),
          avg_very_active_mins = round(mean(VeryActiveMinutes, na.rm = TRUE), 1),
          avg_sedentary_hrs = round(mean(SedentaryMinutes, na.rm = TRUE) / 60, 2),
          .groups = "drop"
        )
      
      day_of_week_summary
        
      
      # User-level activity & logging consistency
      user_summary <- daily_master %>%
        group_by(Id) %>%
        summarise(
          tracked_days = n(),
          avg_steps = mean(TotalSteps, na.rm = TRUE),
          avg_calories = mean(Calories, na.rm = TRUE),
          avg_sedentary_mins = mean(SedentaryMinutes, na.rm = TRUE),
          avg_very_active_mins = mean(VeryActiveMinutes, na.rm = TRUE),
          zero_step_days = sum(TotalSteps == 0, na.rm = TRUE),
          pct_zero_step_days = round(mean(TotalSteps == 0, na.rm = TRUE) * 100, 1),
          sleep_logged_days = sum(!is.na(TotalMinutesAsleep)),
          hr_logged_days = sum(!is.na(avg_hr))
        ) %>%
        arrange(desc(tracked_days))
      
      user_summary
      
      sleep_subset <- daily_master %>%
        filter(!is.na(TotalMinutesAsleep))
      
      # Sleep summary & relationship with daily steps / sedentary time
      sleep_subset %>%
        summarise(
          n_sleep_days = n(),
          avg_sleep_hours = round(mean(TotalMinutesAsleep, na.rm = TRUE) / 60, 2),
          avg_bed_hours = round(mean(TotalTimeInBed, na.rm = TRUE) / 60, 2),
          avg_sleep_efficiency = mean(sleep_efficiency, na.rm = TRUE),
          corr_steps_sleep = cor(TotalSteps, TotalMinutesAsleep, use = "complete.obs"),
          corr_sedentary_sleep = cor(SedentaryMinutes, TotalMinutesAsleep, use = "complete.obs")
        )
      
      hr_subset <- daily_master %>%
        filter(!is.na(avg_hr))
      
      # Compare average heart rate on active vs. low-step days
      hr_subset %>%
        mutate(step_tier = if_else(TotalSteps >= 7500, "7,500+ Steps", "Under 7,500 Steps")) %>%
        group_by(step_tier) %>%
        summarise(
          days = n(),
          mean_of_daily_avg_hr = mean(avg_hr, na.rm = TRUE),
          mean_daily_max_hr = mean(max_hr, na.rm = TRUE),
          avg_vigorous_mets_mins = mean(vigorous_mets_mins, na.rm = TRUE)
        )
      
      daily_master %>%
        filter(!is.na(weight_kg)) %>%
        summarise(
          weight_rows = n(),
          unique_weight_users = n_distinct(Id),
          avg_weight_kg = mean(weight_kg, na.rm = TRUE),
          avg_bmi = mean(bmi, na.rm = TRUE)
        )
      
      # Check sedentary-to-sleep correlation directly
      sleep_subset %>%
        summarise(corr_sedentary_sleep = cor(SedentaryMinutes, TotalMinutesAsleep, use = "complete.obs"))
    
      saveRDS(daily_master, "daily_master_clean.rds")
      
      
      # Segment the 35 users by their personal average daily steps
      user_summary %>%
        mutate(
          activity_tier = case_when(
            avg_steps < 5000 ~ "Sedentary (<5,000 steps)",
            avg_steps < 7500 ~ "Lightly Active (5,000–7,499)",
            avg_steps < 10000 ~ "Moderately Active (7,500–9,999)",
            TRUE ~ "Highly Active (10,000+)"
          )
        ) %>%
        count(activity_tier) %>%
        mutate(pct_users = round(n / sum(n) * 100, 1))
      
      # Check sedentary time vs. sleep correlation (cut off earlier)
      daily_master %>%
        filter(!is.na(TotalMinutesAsleep)) %>%
        summarise(
          corr_sedentary_sleep = round(cor(SedentaryMinutes, TotalMinutesAsleep, use = "complete.obs"), 3),
          corr_steps_calories = round(cor(TotalSteps, Calories, use = "complete.obs"), 3),
          corr_vigorous_mets_cal = round(cor(vigorous_mets_mins, Calories, use = "complete.obs"), 3)
        )
      
        daily_master %>% 
        group_by( source_period) %>%
        summarise( 
          avg_steps = mean(TotalSteps,na.rm = TRUE),
          avg_calories = mean(Calories, na.rm = TRUE)
        )
      
          daily_master %>% 
        filter(!is.na(TotalMinutesAsleep)) %>%
        group_by (day_type) %>%
      summarise( 
        avg_sleep_min =mean(TotalMinutesAsleep, na.rm= TRUE)
          )
      
       #visuals
          coverage_df <- tibble(
            metric = factor(
              c("Daily Activity / Steps", "Minute METs", "Heart Rate", "Sleep Logs", "Weight Logs", "Body Fat %"),
              levels = rev(c("Daily Activity / Steps", "Minute METs", "Heart Rate", "Sleep Logs", "Weight Logs", "Body Fat %"))
            ),
            days = c(1373, 1342, 469, 410, 98, 4),
            pct = round(c(1373, 1342, 469, 410, 98, 4) / 1373 * 100, 1)
          )
          
          #1 total participant with coverage data
          ggplot(coverage_df, aes(x = metric, y = pct)) +
            geom_col(fill = "#2A6F97", width = 0.65) +
            geom_text(aes(label = paste0(pct, "% (n=", days, ")")), hjust = -0.1, size = 3.6) +
            coord_flip() +
            scale_y_continuous(limits = c(0, 118), labels = function(x) paste0(x, "%")) +
            labs(
              title = "Passive Activity Tracking Outperforms Manual & Overnight Logging",
              subtitle = "Percentage of total participant-days with recorded data (n = 1,373 days across 35 users)",
              x = NULL,
              y = "Share of Tracked Days"
            ) +
            theme_minimal(base_size = 12) +
            theme(panel.grid.major.y = element_blank())
          
          # 2 total steps & calories burnt
          ggplot(daily_master, aes(x = TotalSteps, y = Calories, color = VeryActiveMinutes)) +
            geom_point(alpha = 0.65, size = 2) +
            geom_smooth(method = "lm", se = FALSE, color = "#D95F02", linewidth = 1) +
            scale_color_viridis_c(option = "plasma", name = "Very Active\nMinutes") +
            scale_x_continuous(labels = scales::comma) +
            scale_y_continuous(labels = scales::comma) +
            labs(
              title = "Higher Step Counts and Vigorous Minutes Drive Daily Calorie Burn",
              subtitle = "Each point represents one participant-day (n = 1,373)",
              x = "Total Daily Steps",
              y = "Calories Burned"
            ) +
            theme_minimal(base_size = 12)
          
          # 3 time in bed vs actual sleep time
          daily_master %>%
            filter(!is.na(TotalMinutesAsleep)) %>%
            ggplot(aes(x = TotalTimeInBed, y = TotalMinutesAsleep)) +
            geom_point(alpha = 0.6, color = "#4A7C59", size = 2.2) +
            geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray40") +
            labs(
              title = "Users Spend ~39 Minutes Awake in Bed per Night on Average",
              subtitle = "Dashed line = 100% sleep efficiency; average efficiency = 91.6% (n = 410 sleep days)",
              x = "Total Time in Bed (Minutes)",
              y = "Total Minutes Asleep"
            ) +
            theme_minimal(base_size = 12)
          
          # 4 Peak Heart Rate & Vigorous Effort by Step Tier
          daily_master %>%
            filter(!is.na(avg_hr)) %>%
            mutate(step_tier = if_else(TotalSteps >= 7500, "7,500+ Steps\n(n = 299 days)", "Under 7,500 Steps\n(n = 170 days)")) %>%
            ggplot(aes(x = step_tier, y = max_hr, fill = step_tier)) +
            geom_boxplot(alpha = 0.8, width = 0.45, show.legend = FALSE) +
            scale_fill_manual(values = c("#2A6F97", "#89C2D9")) +
            labs(
              title = "Active Step Days Reach ~20 BPM Higher Peak Heart Rates",
              subtitle = "Daily maximum heart rate comparison across logged HR days (n = 469)",
              x = NULL,
              y = "Daily Maximum Heart Rate (BPM)"
            ) +
            theme_minimal(base_size = 12) +
            
            
            theme(panel.grid.major.x = element_blank())
          
          #optian 2
          steps_tier_cal <- daily_master %>%
            mutate(
              step_group = factor(
                case_when(
                  TotalSteps < 5000 ~ "< 5,000",
                  TotalSteps < 7500 ~ "5,000–7,499",
                  TotalSteps < 10000 ~ "7,500–9,999",
                  TRUE ~ "10,000+"
                ),
                levels = c("< 5,000", "5,000–7,499", "7,500–9,999", "10,000+")
              )
            ) %>%
            group_by(step_group) %>%
            summarise(
              avg_cal = mean(Calories, na.rm = TRUE),
              sd_cal = sd(Calories, na.rm = TRUE),
              n = n(),
              .groups = "drop"
            )
          
          ggplot(steps_tier_cal, aes(x = step_group, y = avg_cal, fill = step_group)) +
            geom_col(width = 0.6, show.legend = FALSE) +
            geom_errorbar(
              aes(ymin = pmax(0, avg_cal - sd_cal), ymax = avg_cal + sd_cal),
              width = 0.2,
              color = "gray25"
            ) +
            geom_text(aes(label = paste0(scales::comma(round(avg_cal, 0)), "\n(n=", n, ")")), vjust = -0.6, size = 3.4) +
            scale_fill_brewer(palette = "Blues") +
            scale_y_continuous(limits = c(0, max(steps_tier_cal$avg_cal + steps_tier_cal$sd_cal) * 1.15), labels = scales::comma) +
            labs(
              title = "Average Calories Burned Rises Across Higher Step Tiers",
              subtitle = "Mean daily calories ± 1 SD across step brackets (n = 1,373 participant-days)",
              x = "Daily Step Tier",
              y = "Average Calories Burned"
            ) +
            theme_minimal(base_size = 12) +
            theme(panel.grid.major.x = element_blank())
          
          ggsave("my_bellabeat_chart.png", width = 8, height = 5, dpi = 300)
