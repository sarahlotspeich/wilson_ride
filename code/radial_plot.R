day_levels <- c("Monday: overall health", "Tuesday: vigor", "Wednesday: physical health",
                "Thursday: mental health", "Friday: sleep quality", "Saturday: loneliness")

# shared lookup so both branches produce identical sector labels
day_labels <- c(Monday    = "Monday: overall health",
                Tuesday   = "Tuesday: vigor",
                Wednesday = "Wednesday: physical health",
                Thursday  = "Thursday: mental health",
                Friday    = "Friday: sleep quality",
                Saturday  = "Saturday: loneliness")

# seven graded shades + grey for missing (Missing listed first)
my_colors <- c("Missing" = "grey55",
               "1" = "#fdd49e", "2" = "#fdbb84", "3" = "#f19c7c",
               "4" = "#fc8d59", "5" = "#e34a33", "6" = "#b30000",
               "7" = "#7f0000")

# 1. answered surveys: one row per (week, weekday, Likert score)
answered <- ride_data |>
  dplyr::mutate(dplyr::across(c(Monday, Tuesday, Wednesday, Thursday, Friday, Saturday),
                              ~ as.integer(as.character(.x)))) |>
  dplyr::select(week_group, Monday, Tuesday, Wednesday, Thursday, Friday, Saturday) |>
  pivot_longer(-week_group, names_to = "day_cat", values_to = "score") |>
  filter(!is.na(score)) |>
  mutate(day_cat = unname(day_labels[day_cat])) |>
  count(week_group, day_cat, score, name = "count")

# 2. surveys with no well-being score, attributed to their own weekday
missing <- ride_data |>
  filter(is.na(well_being_score), !is.na(day)) |>
  count(week_group, day, name = "count") |>
  mutate(day_cat = unname(day_labels[as.character(day)]),
         score   = NA_integer_) |>
  select(week_group, day_cat, score, count)

# 3. combine; ensure every week x day sector exists
radial_df <- bind_rows(answered, missing) |>
  mutate(
    day_cat = factor(day_cat, levels = day_levels),
    score_f = factor(if_else(is.na(score), "Missing", as.character(score)),
                     levels = c("Missing", as.character(1:7)))   # Missing before 1
  ) |>
  complete(week_group, day_cat, fill = list(count = 0L))

# 4. radial gridline labels — max is the tallest single bar
max_r    <- max(radial_df$count, na.rm = TRUE)
r_breaks <- pretty(c(0, max_r), n = 8)
r_breaks <- r_breaks[r_breaks > 0 & r_breaks <= max_r]

label_df <- data.frame(x = 0.5, count = r_breaks, label = as.character(r_breaks))

# 5. plot
ggplot(radial_df, aes(x = day_cat, y = count, fill = score_f)) +
  geom_col(position = position_dodge2(preserve = "single", padding = 0.05),
           width = 0.9) +                                        # individual bars
  geom_text(data = label_df,
            aes(x = x, y = count, label = label),
            inherit.aes = FALSE, size = 2.6, colour = "grey30",
            hjust = 0.5, vjust = -0.3) +
  coord_polar(start = 0, clip = "off") +
  facet_wrap(~ week_group, nrow = 2) +
  scale_y_continuous(limits = c(-max_r * 0.18, max_r * 1.05),
                     breaks = r_breaks, expand = c(0, 0)) +
  scale_x_discrete(labels = function(x) gsub(": ", ":\n", x)) +   # wrap onto two lines
  scale_fill_manual(values = my_colors, name = "Well-being score",
                    na.translate = FALSE) +
  labs(
    title    = "Breakdown of the well-being score by day and study week",
    subtitle = "The radius provides the number of surveys belonging to each category; within each day, the grey bar counts surveys with no well-being response.",
    x = NULL, y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.y      = element_blank(),
    axis.ticks.y     = element_blank(),
    axis.text.x      = element_text(size = 10, colour = "grey20", lineheight = 0.9),
    panel.grid.major.x = element_line(colour = "grey88", linewidth = 0.3),
    panel.grid.major.y = element_line(colour = "grey88", linewidth = 0.3),
    panel.grid.minor = element_blank(),
    panel.spacing    = unit(2.5, "lines"),          # room between the four panels
    plot.margin      = margin(10, 40, 10, 40),      # room at the left/right edges
    strip.text       = element_text(face = "bold", size = 12),
    legend.position  = "bottom",
    legend.key.size  = unit(0.5, "cm"),
    legend.text      = element_text(size = 10),
    legend.title     = element_text(size = 11)
  )