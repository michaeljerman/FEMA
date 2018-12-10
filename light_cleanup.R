library(tidyverse)
library(lubridate)
library(lfe)
library(data.table)

df <- fread("~/Downloads/tract.csv",
                     colClasses=c(".geo"="NULL",
                                  "GEOID10"="character")) %>%
    rename(pop = DP0010001,
           pop_male = DP0010020,
           median_age = DP0020001,
           over_18 = DP0040001,
           over_65 = DP0070001,
           pop_white = DP0080003,
           pop_black = DP0080004,
           pop_native = DP0080005,
           pop_asian = DP0080006,
           pop_hispanic = DP0100002,
           pop_white_nonhisp =  DP0110011,
           female_households =  DP0130008,
           households =  DP0130001,
           household_size = DP0160001,
           housing_units = DP0210001,
           rented_units = DP0210003) %>% 
    mutate(STATEFP = substr(GEOID10, 1, 2),
           COUNTYFP = substr(GEOID10, 3, 5),
           pct_male = pop_male/pop,
           pct_under18 = 1-(over_18/pop),
           pct_over65 = (over_65/pop),
           pct_nonwhite = 1-(pop_white_nonhisp/pop),
           pct_black = pop_black/pop,
           pct_hisp = pop_hispanic/pop,
           pct_female_hh = female_households/households,
           pct_rented = rented_units/housing_units,
           pop_dens = 1000000*pop/ALAND10) %>%
    select(GEOID10, STATEFP, COUNTYFP, "2012-04-01":"2018-05-01",
           pop, pop_male, median_age, pct_under18, pct_over65,
           pct_nonwhite, pct_black, pct_hisp, pct_female_hh,
           pct_rented, pop_dens) %>%
    gather(key = date, value = light, "2012-04-01":"2018-05-01") %>%
    mutate(date = as.Date(date)) %>%
    filter(light > 0) %>%
    mutate(loglight = log(light),
           t = (interval(min(date), date) %/% months(1)),
           month = month(date)) %>%
    group_by(GEOID10) %>%
    mutate(loglight_detrend = felm(loglight~t|factor(month))$residuals)

fwrite(df, "data/tract_light_detrend.csv")

