# L09: dates and time ----
# Stat 301-1

# load packages ----


# Exercises ----

## Ex 1 ---- 

#parse means use ymd() dmy() 

# Ex 3: 

mdy(d1) 

ymd(d2) 

dmy(d3) 

mdy(d4)

mdy(d5)

### Ex 4 ----

# function to make datetime 

make_datetime_100 <- function(year, month, day, time) {
  make_datetime(year, month, day, time %/% 100, time %% 100)
}

# scheduled and actual difference equals dep delay 

flights_dt <- flights |> 
  filter(!is.na(dep_time), !is.na(arr_time)) |> 
  mutate(
    dep_time = make_datetime_100(year, month, day, dep_time),
    sched_dep_time = make_datetime_100(year, month, day, sched_dep_time), 
    delay_time_calculated = dep_time - sched_dep_time, 
    dep_delay = dminutes(dep_delay), 
    check = delay_time_calculated == dep_delay,
    .keep = "used"
  )

# not all consistent some don't match 

# how could we fix this?

flights_dt <- flights |> 
  filter(!is.na(dep_time), !is.na(arr_time)) |> 
  mutate(
    dep_time = make_datetime_100(year, month, day, dep_time),
    sched_dep_time = make_datetime_100(year, month, day, sched_dep_time), 
    dep_time_fixed = if_else(dep_delay > 0 & dep_time < sched_dep_time,
                             # add a day if departed next day
                             dep_time + days(1),
                             dep_time,
                             ),
    delay_time_calculated = dep_time_fixed - sched_dep_time, 
    dep_delay = dminutes(dep_delay), 
    check = delay_time_calculated == dep_delay,
    .keep = "used"
  ) 

flights_dt 

# one with error/disparaties

flights_check <- flights |>
  mutate(
    dep_time_mins = (dep_time %/% 100) * 60 + (dep_time %% 100),
    sched_dep_time_mins = (sched_dep_time %/% 100) * 60 + (sched_dep_time %% 100),
    dep_delay_calc = dep_time_mins - sched_dep_time_mins
  ) |>
  filter(!is.na(dep_delay), !is.na(dep_delay_calc))

flights_check |> 
  select(tailnum, dep_time_mins, sched_dep_time_mins, dep_delay, dep_delay_calc) |>
  slice_head(n = 8) |>
  knitr::kable()

flights_check |>
  summarize(consistent = mean(dep_delay == dep_delay_calc)) |> 
  knitr::kable() 

flights_check |>
  summarize(disparities = sum(dep_delay != dep_delay_calc)) |>
  knitr::kable()  

# Ex 6: 

flights_delay_by_day <- flights |>
  mutate(
    date = make_date(year, month, day),
    weekday = wday(date, label = TRUE, abbr = FALSE)
  ) |>
  group_by(weekday) |>
  summarise(
    avg_dep_delay = mean(dep_delay, na.rm = TRUE),
    n = n()
  ) |>
  arrange(avg_dep_delay)

flights_delay_by_day |> 
  knitr::kable()

# Ex 7: 

tibble <- tibble(
  month = month.name,  # 12 month names
  first_day = seq(ymd("2025-01-01"), ymd("2025-12-01"), by = "1 month"),
  weekday = weekdays(seq(ymd("2025-01-01"), ymd("2025-12-01"), by = "1 month"))
)

tibble |> 
  knitr::kable() 

# Case Study: 

tinder_data <- tinder_data |>
  mutate(
    user_birth_date = as.Date(user_birth_date),
    user_create_date = as.Date(user_create_date), 
    age_current = floor(interval(user_birth_date, Sys.Date()) / years(1)), 
    age_joined = floor(interval(user_birth_date, user_create_date) / years(1))
  ) 

ggplot(tinder_data, aes(x = age_current)) +
  geom_histogram(binwidth = 1, fill = "skyblue", color = "black") + 
  scale_x_continuous(limits = c(15, 60)) +
  labs(title = "Distribution of Current Age on Tinder", x = "Age", y = "Count")

ggplot(tinder_data, aes(x = age_joined)) +
  geom_histogram(binwidth = 1, fill = "indianred3", color = "black") + 
  scale_x_continuous(limits = c(15, 60)) +
  labs(title = "Distribution of Age When Joined Tinder", x = "Age", y = "Count") 

# Graduate Challenge: 

tinder_data <- tinder_data |>
  mutate(
    age_current_group = cut(
      age_current,
      breaks = c(17, 20, 25, 30, 35, 40, 50, 100),
      labels = c("18–20", "21–25", "26–30", "31–35", "36–40", "41–50", "50+"),
      right = TRUE,
      ordered_result = TRUE
    ),
    age_joined_group = cut(
      age_joined,
      breaks = c(17, 20, 25, 30, 35, 40, 50, 100),
      labels = c("18–20", "21–25", "26–30", "31–35", "36–40", "41–50", "50+"),
      right = TRUE,
      ordered_result = TRUE
    )
  ) 

ggplot(tinder_data, aes(x = age_current_group)) +
  geom_bar(fill = "skyblue") +
  labs(title = "Bin Distribution of Current Age", x = "Age Group", y = "Count")

ggplot(tinder_data, aes(x = age_joined_group)) +
  geom_bar(fill = "indianred3") +
  labs(title = "Bin Distribution of Age When Joined", x = "Age Group", y = "Count")



