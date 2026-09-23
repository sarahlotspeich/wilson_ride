# Read in Via Ride Data (All Rides Requested During Study Period)
## See code/via_ride_data.R for how these data are cleaned
via_rides <- read.csv("~/Documents/wilson_ride/data/via_ride_data.csv")

# Read in Qualtrics Well-Being Survey Data (All Surveys Started During Study Period)
## See code/qualtrics_wellbeing_survey_data.R for how these data are cleaned
wellbeing_survey <- read.csv("~/Documents/wilson_ride/data/qualtrics_wellbeing_survey_data.csv")

## Make survey_date a date object 
wellbeing_survey <- wellbeing_survey |> 
  dplyr::mutate(survey_date = as.Date(survey_date))

# Additional Data Cleaning / Exclusions
## Exclusion 1: Invalid Via/Rider IDs in the Qualtrics dataset (10 survey attempts removed)
wellbeing_survey <- wellbeing_survey|> 
  dplyr::filter(num_via != "0") ### same, seemingly invalid Via ID of "wilso_0"

# Exclusion 2: Rider IDs that took the survey but had no rides in the Via dataset during the study period (56 riders, 64 survey responses removed)
## Count how many riders, survey attempts were by people who requested no rides
no_rides <- setdiff(unique(wellbeing_survey$num_via), unique(via_rides$Rider_ID))
length(no_rides) ### 56
wellbeing_survey |> 
  dplyr::filter(num_via %in% no_rides) |> 
  nrow() ### 64

## Exclude rows/survey attempts from rider IDs with no ride requests during the entire study period
wellbeing_survey <- wellbeing_survey |> 
  dplyr::filter(!(num_via %in% no_rides))

# Coding/Re-Coding Variables
## 1: The Likert scale for Saturday's well-being question was the reverse to all the other days, since 1 = never lonely (the best) and 7 = very often lonely (the worst). So, we had to reverse wellbeing when day == "Saturday" for consistency across all six days' well-being questions.
wellbeing_survey <- wellbeing_survey |> 
  dplyr::mutate(wellbeing = dplyr::if_else(condition = day == "Saturday", 
                                           true = 8 - wellbeing, 
                                           false = wellbeing))

## 2: From the ride request creation time / survey start time, we created categorical variables in both the Via and Qualtrics datasets for the time_of_day, equal to "Morning" if before 12:00pm, "Afternoon" if between 12:00-5:00pm, and "Evening" if after 5:00pm.
## Add time_of_day variable to Qualtrics well-being surveys
via_rides <- via_rides |> 
  dplyr::mutate(
    time_of_day = dplyr::case_when(
      as.integer(substr(creation_time, 1, 2)) < 12 ~ "Morning",
      as.integer(substr(creation_time, 1, 2)) < 18 ~ "Afternoon",
      TRUE ~ "Evening"
    ), 
    time_of_day = factor(x = time_of_day, 
                         levels = c("Morning", "Afternoon", "Evening"))
  )
table(via_rides$time_of_day)

# 3: Make trip purpose a more interpretable factor variable with readable level labels.
## Convert trip_purpose from numeric --> factor 
wellbeing_survey <- wellbeing_survey |> 
  dplyr::mutate(trip_purpose = factor(x = trip_purpose, 
                                      levels = c(1:7, 9:11, 8),
                                      labels = c("Going to work/applying for jobs", 
                                                 "Going to the grocery store", 
                                                 "Going to a store (not grocery)", 
                                                 "Going out to eat", 
                                                 "Going to the doctor", 
                                                 "Going to school",
                                                 "Going to home", 
                                                 "Running errands", 
                                                 "Exercise", 
                                                 "Visiting family/friends", 
                                                 "Other")))

# 4: Make Likert scale well-being survey responses an ordered factor. 
## Convert trip_purpose from numeric --> factor 
wellbeing_survey <- wellbeing_survey |> 
  dplyr::mutate(wellbeing = factor(x = wellbeing, 
                                   levels = 1:7))

# Merging Microtransit + Well-Being Survey Data 
## Extract riders' first rides per day during the survey weeks from the Via dataset 
first_rides <- via_rides |> 
  dplyr::filter(
    study_week %in% paste("Study Week", seq(2, 8, by = 2)), ## Subset to rides requested during survey weeks (2, 4, 6, 8)
    first_ride_of_day, ## Subset to first rides per day 
    Booking_Method == "Mobile Application" ## Subset to rides requested through mobile app
  )

via_rides |> 
  dplyr::filter(first_ride_of_day) |> 
  dplyr::group_by(Booking_Method, study_week) |> 
  dplyr::summarize(num = dplyr::n()) |> 
  dplyr::filter(Booking_Method != "Mobile Application", 
                study_week %in% paste("Study Week", seq(2, 8, by = 2)))

# Keep only columns needed 
via_rides_sub <- via_rides |> 
  dplyr::select(Rider_ID, creation_date, Request_Status, Ride_Duration, Ride_Distance) |> 
  dplyr::mutate(creation_date = as.Date(creation_date)) ## make creation_date a date 

# Create many-to-many join of these riders' ride requests to themselves 
all_rider_metrics <- first_rides |> 
  dplyr::select(Rider_ID, creation_date, creation_time, Request_Creation_Time, 
                Booking_Method, study_week, time_of_day, day) |> ## keep only identifier columns 
  dplyr::rename(survey_date = creation_date, 
                survey_time = creation_time, 
                survey_time_of_day = time_of_day) |> ## rename to avoid confusion
  dplyr::mutate(
    survey_date = as.Date(survey_date), ## make survey_date a date 
    week_before_survey = survey_date - 7) |>  ## create variable for 1 week prior
  dplyr::left_join(y = via_rides_sub, 
                   by = dplyr::join_by(
                     Rider_ID == Rider_ID, ## Must match ID 
                     survey_date > creation_date, ## and be before survey date 
                     week_before_survey <= creation_date ## but no more than 7 days before 
                   ),
                   relationship = "many-to-many")

# Calculate summaries of ridership within 7 days of survey attempt 
all_rider_metrics <- all_rider_metrics |> 
  ## group by ID, survey date, day (in case of multiple surveys on a given date)
  dplyr::group_by(Rider_ID, survey_date, Request_Creation_Time, 
                  Booking_Method, study_week, day, survey_time_of_day) |> 
  dplyr::summarize(
    weekly_rides_requested = sum(!is.na(creation_date)), 
    weekly_rides_completed = sum(Request_Status == "Completed", na.rm = TRUE), 
    weekly_prop_rides_completed = mean(Request_Status == "Completed", na.rm = TRUE), 
    weekly_total_ride_duration = sum(Ride_Duration, na.rm = TRUE), 
    weekly_total_ride_distance = sum(Ride_Distance, na.rm = TRUE), 
    weekly_mean_ride_duration = mean(Ride_Duration, na.rm = TRUE), 
    weekly_mean_ride_distance = mean(Ride_Distance, na.rm = TRUE)
  ) 

# If riders had no ride requests up to 7 days before, replace NaN metrics with 0s
all_rider_metrics <- all_rider_metrics |> 
  ## if no past-week ride requests --> assume all metrics = 0
  dplyr::mutate(
    dplyr::across(
      c("weekly_prop_rides_completed", 
        "weekly_mean_ride_duration", 
        "weekly_mean_ride_distance"), 
      ~ dplyr::coalesce(.x, 0)))

# Merge ridership metrics into well-being survey attempts
all_rider_metrics <- all_rider_metrics |>
  dplyr::left_join(y = wellbeing_survey |> 
                     dplyr::select(-c(start_time, end_date, end_time, recorded_date, recorded_time,  -study_week)), 
                   by = dplyr::join_by(
                     Rider_ID == num_via, 
                     survey_date == survey_date, 
                     study_week == study_week, 
                     day == day)
  ) |>
  ## if no ride requests --> assume all metrics = 0
  dplyr::mutate(dplyr::across(starts_with("weekly"), ~ dplyr::coalesce(.x, 0)))
all_rider_metrics |> 
  write.csv("~/Documents/wilson_ride/data/analytic_dataset.csv", 
            row.names = FALSE)
