library(tidyverse)
library(lfe)
library(data.table)

df.state <- read.csv("data/state.txt", sep="|",
                     colClasses="character") %>%
    rename(STATEFP = STATE, state=STUSAB) %>%
    select(STATEFP, state)

df.fema <- fread("data/DisasterDeclarationsSummaries.csv",
                    colClasses=c("state"="character")) %>%
    filter(!is.na(placeCode)) %>%
    filter(substr(as.character(placeCode), 1,2)=="99") %>%
    mutate(COUNTYFP = substr(as.character(placeCode), 3,5),
           dis_date = as.Date(paste0(substr(incidentBeginDate, 1, 7),
                                     "-01"), "%Y-%m-%d")) %>%
    left_join(df.state) %>%
    group_by(STATEFP, COUNTYFP, dis_date) %>%
    summarize(incidentType = incidentType[1],
              title = title[1]) %>%
    ungroup() %>%
    mutate(statecounty = paste0(as.numeric(STATEFP), as.numeric(COUNTYFP))) %>%
    select(incidentType, title, statecounty, dis_date) 


df <- fread("data/loglight_growth.csv",
               colClasses=c("GEOID10"="character")) %>%
    mutate(statecounty = paste0(as.numeric(STATEFP), as.numeric(COUNTYFP)),
           dis_date = as.Date(dis_date)) %>%
    left_join(df.fema)

fwrite(df, "data/loglight_growth_clean.csv")

dfl.f <- df %>%
    filter(FEMA_tract == 1)

lm30 <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                   I(`0`-`-1`) |
                 factor(COUNTYFP):factor(dis_date) | 0 |
                 COUNTYFP, data=dfl.f)
summary(lm30)

lm30.c <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                   I(`0`-`-1`) +
                   I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                   pct_over65 + pct_female_hh + pct_rented + I(log(pop_dens)) |
                   factor(COUNTYFP):factor(dis_date) | 0 |
                   COUNTYFP, data=dfl.f)
summary(lm30.c)

lm60 <- felm(I(`6`-`0`) ~ pct_hisp + pct_black +
                 I(`0`-`-1`) |
                 factor(COUNTYFP):factor(dis_date) | 0 |
                 COUNTYFP, data=dfl.f)                 
summary(lm60)

lm60.c <- felm(I(`6`-`0`) ~ pct_hisp + pct_black +
                   I(`0`-`-1`) +
                   I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                   pct_over65 + pct_female_hh + pct_rented + I(log(pop_dens)) |
                   factor(COUNTYFP):factor(dis_date) | 0 |
                   COUNTYFP, data=dfl.f)
summary(lm60.c)

lm120 <- felm(I(`12`-`0`) ~ pct_hisp + pct_black +
                   I(`0`-`-1`) |
           factor(COUNTYFP):factor(dis_date) | 0 | COUNTYFP, data=dfl.f)
summary(lm120)

lm120.c <- felm(I(`12`-`0`) ~ pct_hisp + pct_black +
                   I(`0`-`-1`) +
                   I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                   pct_over65 + pct_female_hh + pct_rented + I(log(pop_dens)) |
           factor(COUNTYFP):factor(dis_date) | 0 | COUNTYFP, data=dfl.f)
summary(lm120.c)






lm30.c <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                   I(`0`-`-1`) +
                   I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                   pct_over65 + pct_female_hh + pct_rented + I(log(pop_dens)) |
           factor(COUNTYFP):factor(dis_date) | 0 | COUNTYFP, data=dfl.f)
summary(lm30.c)


lm63.c <- felm(I(`6`-`3`) ~ pct_hisp + pct_black +
                   I(`3`-`-1`) +
                   I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                   pct_over65 + pct_female_hh + pct_rented + I(log(pop_dens)) |
           factor(COUNTYFP):factor(dis_date) | 0 | COUNTYFP, data=dfl.f)
summary(lm63.c)

lm96.c <- felm(I(`9`-`6`) ~ pct_hisp + pct_black +
                   I(`6`-`-1`) +
                   I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                   pct_over65 + pct_female_hh + pct_rented + I(log(pop_dens)) |
           factor(COUNTYFP):factor(dis_date) | 0 | COUNTYFP, data=dfl.f)
summary(lm96.c)

lm129.c <- felm(I(`12`-`9`) ~ pct_hisp + pct_black +
                   I(`9`-`-1`) +
                   I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                   pct_over65 + pct_female_hh + pct_rented + I(log(pop_dens)) |
                   factor(COUNTYFP):factor(dis_date) | 0 | COUNTYFP, data=dfl.f)
summary(lm129.c)



## Disaster types
df.h <- dfl.f %>%
    filter(incidentType == "Hurricane")
lmh <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                   I(`0`-`-1`) +
                   I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                   pct_over65 + pct_female_hh + pct_rented + I(log(pop_dens)) |
                   factor(COUNTYFP):factor(dis_date) | 0 |
                   COUNTYFP, data=df.h)
summary(lmh)

df.ss <- dfl.f %>%
    filter(incidentType == "Severe Storm(s)")
lmss <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                   I(`0`-`-1`) +
                   I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                   pct_over65 + pct_female_hh + pct_rented + I(log(pop_dens)) |
                   factor(COUNTYFP):factor(dis_date) | 0 |
                   COUNTYFP, data=df.ss)
summary(lmss)

df.f <- dfl.f %>%
    filter(incidentType == "Flood")
lmf <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                   I(`0`-`-1`) +
                   I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                   pct_over65 + pct_female_hh + pct_rented + I(log(pop_dens)) |
                   factor(COUNTYFP):factor(dis_date) | 0 |
                   COUNTYFP, data=df.f)
summary(lmf)


df.s <- dfl.f %>%
    filter(incidentType == "Snow")
lms <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                   I(`0`-`-1`) +
                   I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                   pct_over65 + pct_female_hh + pct_rented + I(log(pop_dens)) |
                   factor(COUNTYFP):factor(dis_date) | 0 |
                   COUNTYFP, data=df.s)
summary(lms)

df.is <- dfl.f %>%
    filter(incidentType == "Severe Ice Storm")
lmis <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                   I(`0`-`-1`) +
                   I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                   pct_over65 + pct_female_hh + pct_rented + I(log(pop_dens)) |
                   factor(COUNTYFP):factor(dis_date) | 0 |
                   COUNTYFP, data=df.is)
summary(lmis)











dfb <- df %>%
    filter(border_tract == 1)

lmb <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                FEMA_tract + pct_hisp:FEMA_tract + pct_black:FEMA_tract +
                I(`0`-`-1`) |
                title | 0 | title, data=dfb)
summary(lmb)

lmb.c <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                FEMA_tract + pct_hisp:FEMA_tract + pct_black:FEMA_tract +
                I(`0`-`-1`) +
                I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                pct_over65 + pct_female_hh + pct_rented + I(log(pop_dens)) +
                I(log(pop)):FEMA_tract + I(pop_male/pop):FEMA_tract +
                median_age:FEMA_tract + pct_under18:FEMA_tract +
                pct_over65:FEMA_tract + pct_female_hh:FEMA_tract +
                pct_rented:FEMA_tract |               
                title | 0 | title, data=dfb)
summary(lmb.c)

lmb12 <- felm(I(`12`-`0`) ~ pct_hisp + pct_black +
                FEMA_tract + pct_hisp:FEMA_tract + pct_black:FEMA_tract +
                I(`0`-`-1`) |
                title | 0 | title, data=dfb)
summary(lmb12)

lmb.12.c <- felm(I(`12`-`0`) ~ pct_hisp + pct_black +
                FEMA_tract + pct_hisp:FEMA_tract + pct_black:FEMA_tract +
                I(`0`-`-1`) +
                I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                pct_over65 + pct_female_hh + pct_rented + I(log(pop_dens)) |
                title | 0 | title, data=dfb)
summary(lmb.12.c)
