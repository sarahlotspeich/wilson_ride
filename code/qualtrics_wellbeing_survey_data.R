# Read in raw well-being survey data (from Qualtrics)
wellbeing_survey <- readr::read_csv(
  file = "~/Documents/wilson_ride/data/USE__May 25 2026__Wilson_SLJLMS .csv",
  skip = 3, # drop 3 top rows (the column names were weird coming out of Qualtrics)
  col_names = c( # then specify our own column names, since we dropped the weird ones
    "start_date_time", "end_date", "IPaddress", "progress", "duration",
    "finished", "recorded_date", "response_ID", "recipient_last_name",
    "latitude", "longitude", "Q_recaptcha_score", "phone_NO",
    "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday",
    "trip_purpose", "trip_purpose_text", "comments",
    "Q_recaptcha_status", "Q_recaptcha_error", "day", "via", "incentive")
  ) 

# Define the levels for the incentive variable
wellbeing_survey <- wellbeing_survey |> 
  dplyr::mutate(
    incentive = factor(x = incentive, 
                       levels = c("No Rides", "1 Free Ride", "2 Free Rides"))
    )

# Re-code the daily Likert survey responses from numeric --> factor 
wellbeing_survey <- wellbeing_survey |> 
  dplyr::mutate(
    dplyr::across(.cols = Monday:Saturday, .fns = as.factor)
  )

# Re-code finished indicator from numeric --> logical 
wellbeing_survey <- wellbeing_survey |> 
  dplyr::mutate(
    finished  = finished == 1
  )

# Merge in and try to re-group the text responses for trip purpose 
## Going to work (1)
## Going to the grocery store (2)
## Going to a store (not grocery) (3)
## Going out to eat (4)
## Going to the doctor (5)
## Going to school (6)
## Going to home (7)
## Running errands (9)
## Exercise (10)
## Visiting family/friends (11)
group_other_purposes <- read.csv("~/Documents/wilson_ride/data/trip_purpose_text.csv") |> 
  dplyr::mutate(trip_purpose2 = dplyr::if_else(
    condition = is.na(trip_purpose2), 
    true = 8, 
    false = trip_purpose2)
    ) 
wellbeing_survey <- wellbeing_survey |> 
  dplyr::left_join(group_other_purposes) |> 
  dplyr::mutate(
    trip_purpose = dplyr::if_else(
      condition = (trip_purpose == 8 & !is.na(trip_purpose_text)), 
      true = trip_purpose2, 
      false = trip_purpose), 
    trip_purpose = as.factor(trip_purpose)) ## convert numeric --> factor 

# Format dates appropriately (format is m/d/Y H:M, eastern time)
wellbeing_survey <- wellbeing_survey |>
  dplyr::mutate(
    across(c(start_date_time, end_date, recorded_date),
           ~ lubridate::mdy_hm(.x, tz = "America/New_York"))
  )

# Remove unwanted variables
wellbeing_survey <- wellbeing_survey |>
  dplyr::select(-c(Q_recaptcha_score, Q_recaptcha_status, Q_recaptcha_error,
                   recipient_last_name, response_ID, IPaddress, phone_NO, 
                   trip_purpose_text, trip_purpose2, comments))

# Rename end/record date columns
wellbeing_survey <- wellbeing_survey |>
  dplyr::rename(end_date_time = end_date, 
                recorded_date_time = recorded_date)

# Clean up date/time variables 
wellbeing_survey <- wellbeing_survey |>
  dplyr::mutate(
    survey_date = lubridate::date(start_date_time),
    start_time = hms::as_hms(start_date_time),
    end_date = lubridate::date(end_date_time),
    end_time = hms::as_hms(end_date_time),
    recorded_date = lubridate::date(recorded_date_time),
    recorded_time = hms::as_hms(recorded_date_time),
    day = stringr::str_extract(day, "^\\w+"),
    study_week = paste("Study Week", floor(as.numeric(survey_date - lubridate::ymd("2026-03-30")) / 7) + 1), 
    study_week = factor(x = study_week, levels = paste("Study Week", 1:8))
  ) |> 
  dplyr::arrange(study_week, desc(progress), start_date_time) ## arrange by week, progress, start date/time
## NOTE: no rows with NA study_week 
## (the 2 Ishara previously found are Apr 27 and Apr 29, which now fall in Study Week 5. when she was re-coding 
## she hadn't considered the weeks that didn't offer an incentive which were weeks 1,3,5,7 & 9. Therefore, they were labeled NA. 
## So rows belonging to Apr 27 and Apr 29, now belonging to week 5 should actually be excluded from the wellbeing_survey dataset.)


# Create separate column for numeric part of rider's Via ID
wellbeing_survey <- wellbeing_survey |> 
  dplyr::mutate(num_via = sub(pattern = ".*_", replacement = "", x = via)) 

# Reorder/remove unwanted columns 
wellbeing_survey <- wellbeing_survey |> 
  dplyr::select(survey_date, start_time, end_date, end_time,
                recorded_date, recorded_time, duration, num_via, 
                dplyr::everything(), 
                -c(start_date_time, end_date_time, recorded_date_time, via))

# Convert from wide (all rows have Mon-Sat, regardless of actual survey day) 
## --> long (one row each for the actual days)
wellbeing_survey <- wellbeing_survey |> 
  tidyr::pivot_longer(cols = Monday:Saturday, 
                      names_to = "survey_day", 
                      values_to = "wellbeing") |> 
  ## Keep well-being responses from the appropriate survey day/question only
  dplyr::filter(day == survey_day) |> 
  ## Then remove survey_day, since it's now redundant for day 
  dplyr::select(-survey_day)

# Save cleaned wellbeing_survey data 
wellbeing_survey |> 
  write.csv("~/Documents/wilson_ride/data/qualtrics_wellbeing_survey_data.csv", 
            row.names = FALSE)
