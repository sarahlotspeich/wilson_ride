raw <- read_csv(
  "USE__May 25 2026__Wilson_SLJLMS .csv",
  skip = 3,                 # drop 3 top rows
  col_names = c(            # variable names
    "start_date_time", "end_date", "IPaddress", "progress", "duration",
    "finished", "recorded_date", "response_ID", "recipient_last_name",
    "latitude", "longitude", "Q_recaptcha_score", "phone_NO",
    "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday",
    "trip_purpose", "trip_purpose_text", "comments",
    "Q_recaptcha_status", "Q_recaptcha_error", "day", "via", "incentive"
  ),
  col_types = cols(.default = col_character()),  # read all as text, converted below
  na = c("", "NA")          # set missing values to NA
)
ride_data <- raw %>%
  mutate(
    
    #Re-code variable incentive
    incentive = case_match(incentive,
                           "No Rides"     ~ 0,
                           "1 Free Ride"  ~ 1,
                           "2 Free Rides" ~ 2),
    
    # Dates & Times (format is m/d/Y H:M, eastern time)
    across(c(start_date_time, end_date, recorded_date),
           ~ mdy_hm(.x, tz = "America/New_York")),
    # numeric fields
    across(c(progress, duration, latitude, longitude), as.numeric),
    # logical / categorical
    finished  = as.logical(as.integer(finished)),  # 1 = TRUE, 0 = FALSE
    Monday = as.factor(Monday),       #1-7 likert scale
    Tuesday = as.factor(Tuesday),     #1-7 likert scale
    Wednesday = as.factor(Wednesday), #1-7 likert scale
    Thursday = as.factor(Thursday),   #1-7 likert scale
    Friday = as.factor(Friday),       #1-7 likert scale
    Saturday = as.factor(Saturday),   #1-7 likert scale
    trip_purpose  = as.integer(trip_purpose),  #1-8 likert scale
    incentive = as.factor(incentive)
    
  )
#Remove unwatnted variables
ride_data <- ride_data %>%
  select(-c(Q_recaptcha_score, Q_recaptcha_status, Q_recaptcha_error,
            recipient_last_name, response_ID, IPaddress, phone_NO, trip_purpose_text, comments))
# using summary statistics it was noticed that IPAddress is not unique to a person, and provided no valuable information.

ride_data <- as.data.frame(ride_data)

#rename 
ride_data <- ride_data |>
  rename(end_date_time = end_date, recorded_date_time = recorded_date)

#response_ID is a per-submission unique ID
#each individual can have more than one IPaddress
#rearrange rows
ride_data <- ride_data %>%
  mutate(
    survey_date = as_date(start_date_time),     # drop time, keep the date
    start_time = hms::as_hms(start_date_time),
    end_date = as_date(end_date_time),
    end_time = hms::as_hms(end_date_time),
    recorded_date = as_date(recorded_date_time),
    recorded_time = hms::as_hms(recorded_date_time),
    day = str_extract(day, "^\\w+"),
    week_group = case_when(
      survey_date >= ymd("2026-04-06") & survey_date <= ymd("2026-04-11") ~ "Apr 6-11",
      survey_date >= ymd("2026-04-20") & survey_date <= ymd("2026-04-25") ~ "Apr 20-25",
      survey_date >= ymd("2026-05-04") & survey_date <= ymd("2026-05-09") ~ "May 4-9",
      survey_date >= ymd("2026-05-18") & survey_date <= ymd("2026-05-23") ~ "May 18-23",
      TRUE ~ NA_character_
    ),
    week_group = factor(week_group,
                        levels = c("Apr 6-11", "Apr 20-25", "May 4-9", "May 18-23"))
  ) %>% 
  arrange(week_group, desc(progress), start_date_time)  # group -> progress -> start_date_time
#remove 2 rows which had NA for week_group
ride_data <- ride_data[!is.na(ride_data$week_group), ] 
#removed 10 rows where via ID is "wilso_0"
ride_data <- ride_data |>
  mutate(unique_id   = str_extract(as.character(via), "\\d{7}")   
         #,has_survey = TRUE    # intrduce a variable to marks rows that carry a survey
  ) |>
  filter(!is.na(unique_id))

#remove unwanted rows after adjustments
ride_data <- ride_data %>%
  select(-c(start_date_time, end_date_time, recorded_date_time, via))


ride_data <- ride_data |>
  relocate(survey_date, start_time, end_date, end_time,recorded_date, recorded_time, duration, unique_id)

# convert columns day and week_group into factors
ride_data <- ride_data |>
  mutate(
    day = factor(day,
                 levels = c("Monday","Tuesday","Wednesday",
                            "Thursday","Friday","Saturday")),
    week_group = factor(week_group,
                        levels = c("Apr 6-11","Apr 20-25","May 4-9","May 18-23"))
  )

head(ride_data)