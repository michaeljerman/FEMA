library(tidyverse)
library(lfe)
library(rgdal)
library(rgeos)

df.state <- read.csv("data/state.txt", sep="|",
                     colClasses="character") %>%
    rename(STATEFP = STATE, state=STUSAB) %>%
    select(STATEFP, state)

disasters <- c("Hurricane", "Severe Storm(s)", "Flood",
               "Severe Ice Storm", "Snow", "Earthquake",
               "Volcano", "Coastal Storm")

df.fema <- read.csv("data/DisasterDeclarationsSummaries.csv",
                    colClasses=c("state"="character")) %>%
    filter(!is.na(placeCode), incidentType %in% disasters) %>%
    filter(substr(as.character(placeCode), 1,2)=="99") %>%
    mutate(COUNTYFP = substr(as.character(placeCode), 3,5),
           date = as.Date(paste0(substr(incidentBeginDate, 1, 7),
                                     "-01"), "%Y-%m-%d")) %>%
    left_join(df.state) %>%
    group_by(STATEFP, COUNTYFP, date) %>%
    summarize(disasterType = disasterType[1],
              incidentType = incidentType[1],
              title = title[1]) 

df.tract <- read.csv("~/Downloads/tract.csv",
                     colClasses=c(".geo"="NULL",
                                  "system.index"="NULL",
                                  "GEOID10"="character")) %>%
    mutate(STATEFP = substr(GEOID10, 1, 2),
           COUNTYFP = substr(GEOID10, 3, 5),
           pop = DP0010001,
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
    gather(key = date, value = light, X2012.04.01:X2018.05.01) %>%
    mutate(date = as.Date(paste0(substr(date, 10, 11), "-",
                                 substr(date, 7, 8), "-",
                                 substr(date, 2, 5), "-"),
                          "%d-%m-%Y")) %>%
    select(GEOID10, STATEFP, COUNTYFP, date, light,
           pop, pop_male, median_age, over_18, over_65,
           pop_white, pop_black, pop_native, pop_asian,
           pop_hispanic, pop_white_nonhisp, female_households,
           households, household_size, housing_units,
           rented_units, ALAND10, AWATER10) 

df <- left_join(df.tract, df.fema) 

write.csv(df, "data/big_files/viirs_tract_fema.csv", row.names=F)

## dis_id <- df.fema$disasterNumber %>% unique()

## dis_df_fun <- function(i){

##     df.dis <- df.fema %>%
##         filter(disasterNumber == i) %>%
##         left_join(df.gg)

##     dis_counties <- counties[counties@data$GEOID %in%
##                              unique(df.dis$GEOID),]

##     t <- gTouches(counties, dis_counties, byid=T, returnDense=F)
##     t2 <- unlist(lapply(t, function(x) length(x) > 0))

##     touch_geoid <- counties$GEOID[t2]
##     nodis_geoid <- touch_geoid[!(touch_geoid %in% dis_counties$GEOID)]
##     ## nodis_counties <- counties[counties$GEOID %in% nodis_geoid,]
##     dis_date <- df.dis$dis_date[1]

##     df.i <- df.gg %>%
##         filter(GEOID %in% nodis_geoid |
##                GEOID %in% counties$GEOID[t2]) %>%
##         mutate(dis_date = dis_date,
##                FEMA_county = ifelse(GEOID %in% nodis_geoid, 0, 1),
##                storm_id = i)

##     print(dis_date)
##     return(df.i)
## }

## df_list <- map(dis_id, dis_df_fun) 

## ## df <- do.call(rbind, df_list) %>%
## ##     group_by(GEOID, date, dis_date, COUNTYFP, STATEFP) %>%
## ##     summarize(light=mean(light),
## ##               FEMA_county = max(FEMA_county),
## ##               storm_id = max(storm_id))


## ## write.csv(df, "data/county_lights_fema.csv", row.names=F)

## df <- read.csv("data/county_lights_fema.csv",
##                      colClasses=c("COUNTYFP"="character",
##                                   "STATEFP"="character",
##                                   "GEOID"="character"))

## df.census <- read.csv("data/census_edit.csv", colClasses=c("fips"="character")) %>%
##     mutate(COUNTYFP = substr(fips, 3,5), STATEFP = substr(fips, 1,2)) %>%
##     right_join(df)

## write.csv(df.census, "data/lights_fema_census.csv", row.names=F)

