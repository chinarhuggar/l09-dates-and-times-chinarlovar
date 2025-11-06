# L09: dates and time ----
# Stat 301-1

# load packages ----


# Exercises ----

## Ex 1 ---- 

#parse means use ymd() dmy() 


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
