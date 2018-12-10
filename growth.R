library(tidyverse)
library(lfe)
library(lubridate)
library(data.table)


## df <- fread("viirs_tract_fema.csv",
##                colClasses=c("GEOID10"="character",
##                             "STATEFP" = "character",
##                             "COUNTYFP" = "character")) 

## g.samp <- sample(unique(df$GEOID10), 1000)

## df1 <- df %>%
##     ## filter(GEOID10 %in% g.samp, light > 0) %>%
##     filter(light > 0) %>%
##     mutate(dis = as.numeric(!is.na(incidentType)),
##            date = as.Date(date)) %>% 
##     group_by(GEOID10) %>%
##     mutate(dis_tract = max(dis)) %>% 
##     ungroup() %>%
##     filter(dis_tract == 1) %>%
##     group_by(GEOID10) %>% 
##     mutate(dis_date = max(date[dis == T]),
##            month = as.factor(month(date)),
##            year = as.factor(year(date)),
##            tau = (interval(dis_date, date) %/% months(1)),
##            loglight = log(light),
##            loglight_tm1 = ifelse(length(loglight[tau==-1])>0,
##                                  loglight[tau==-1], NA),
##            loglight_t0 = ifelse(length(loglight[tau==0])>0,
##                                 loglight[tau==0], NA),
##            loglight_t1 = ifelse(length(loglight[tau==1])>0,
##                                 loglight[tau==1], NA),
##            loglight_t2 = ifelse(length(loglight[tau==2])>0,
##                                 loglight[tau==2], NA),
##            loglight_t3 = ifelse(length(loglight[tau==3])>0,
##                                 loglight[tau==3], NA),
##            loglight_t4 = ifelse(length(loglight[tau==4])>0,
##                                 loglight[tau==4], NA),
##            loglight_t5 = ifelse(length(loglight[tau==5])>0,
##                                 loglight[tau==5], NA),
##            loglight_t6 = ifelse(length(loglight[tau==6])>0,
##                                 loglight[tau==6], NA),
##            loglight_t7 = ifelse(length(loglight[tau==7])>0,
##                                 loglight[tau==7], NA),
##            loglight_t8 = ifelse(length(loglight[tau==8])>0,
##                                 loglight[tau==8], NA),
##            loglight_t9 = ifelse(length(loglight[tau==9])>0,
##                                 loglight[tau==9], NA),
##            loglight_t10 = ifelse(length(loglight[tau==10])>0,
##                                  loglight[tau==10], NA),
##            loglight_t11 = ifelse(length(loglight[tau==11])>0,
##                                  loglight[tau==11], NA),
##            loglight_t12 = ifelse(length(loglight[tau==12])>0, 
##                                  loglight[tau==12], NA),
##            loglight_t13 = ifelse(length(loglight[tau==13])>0, 
##                                  loglight[tau==13], NA)) %>%
##     ungroup() %>%
##     mutate(g1 = loglight_t2 - loglight_t1,
##            g2 = loglight_t3 - loglight_t1,
##            g3 = loglight_t4 - loglight_t1,
##            g4 = loglight_t5 - loglight_t1,
##            g5 = loglight_t6 - loglight_t1,
##            g6 = loglight_t7 - loglight_t1,
##            g7 = loglight_t8 - loglight_t1,
##            g8 = loglight_t9 - loglight_t1,
##            g9 = loglight_t10 - loglight_t1,
##            g10 = loglight_t11 - loglight_t1,
##            g11 = loglight_t12 - loglight_t1,
##            g12 = loglight_t13 - loglight_t1) %>% 
##     group_by(GEOID10) %>%
##     summarize(g1 = mean(g1),
##               g2 = mean(g2),
##               g3 = mean(g3),
##               g4 = mean(g4),
##               g5 = mean(g5),
##               g6 = mean(g6),
##               g7 = mean(g7),
##               g8 = mean(g8),
##               g9 = mean(g9),
##               g10 = mean(g10),
##               g11 = mean(g11),
##               g12 = mean(g12),
##               loglight_tm1 = loglight_tm1[1],
##               loglight_t1 = loglight_t1[1],
##               pct_black = pop_black[1]/pop[1],
##               pct_hisp = pop_hispanic[1]/pop[1],
##               pct_nonwhite = 1-pop_white_nonhisp[1]/pop[1],
##               pct_asian = pop_asian[1]/pop[1],
##               pop = pop[1],
##               pop_male = pop_male[1],
##               median_age = median_age[1],
##               over_18 = over_18[1],
##               over_65 = over_65[1],
##               pct_female_hh = female_households[1]/households[1],
##               hh_size = household_size[1],
##               pct_rental = rented_units[1]/housing_units[1],
##               pop_dens = pop/(ALAND10[1]/1000000),
##               type = incidentType[1],
##               state = STATEFP[1],
##               area = ALAND10[1]/1000000)
              
## fwrite(df1, "growth.csv")

###### End cleanup
###### Begin regressions

df <- fread("data/growth.csv")

### Baseline
g1 <- nls(g1 ~ (1-exp(-(l-g*pct_nonwhite)))*
              (loglight_tm1-loglight_t1),
            data=df, start=list(l=0, g=0))
summary(g1)


g3 <- nls(g3 ~ (1-exp(-(l-g*pct_nonwhite)*3))*
                (loglight_tm1-loglight_t1),
            data=df, start=list(l=0, g=0))
summary(g3)

g6 <- nls(g6 ~ (1-exp(-(l-g*pct_nonwhite)*6))*
                (loglight_tm1-loglight_t1),
            data=df, start=list(l=0, g=0))
summary(g6)

g9 <- nls(g10 ~ (1-exp(-(l-g*pct_nonwhite)*9))*
                (loglight_tm1-loglight_t1),
            data=df, start=list(l=.9, g=.9))
summary(g9)

g12 <- nls(g12 ~ (1-exp(-(l-g*pct_nonwhite)*12))*
                (loglight_tm1-loglight_t1),
            data=df, start=list(l=0, g=0))
summary(g12)


### By race
g1.r <- nls(g1 ~ (1-exp(-(l - gb*pct_black -
                        gh*pct_hisp)))*
              (loglight_tm1-loglight_t1),
            data=df, start=list(l=0, gb=0, gh=0))
summary(g1.r)

g3.r <- nls(g3 ~ (1-exp(-(l-gb*pct_black -
                        gh*pct_hisp)*3))*
                (loglight_tm1-loglight_t1),
            data=df, start=list(l=0, gb=0, gh=0))
summary(g3.r)

g6.r <- nls(g6 ~ (1-exp(-(l-gb*pct_black -
                        gh*pct_hisp)*6))*
                (loglight_tm1-loglight_t1),
            data=df, start=list(l=0, gb=0, gh=0))
summary(g6.r)

g9.r <- nls(g10 ~ (1-exp(-(l-gb*pct_black -
                        gh*pct_hisp)*9))*
                (loglight_tm1-loglight_t1),
            data=df, start=list(l=.9, gb=.9, gh=.9))
summary(g9.r)



### Controls
s <- 0.0

g1.c <- nls(g3 ~ (1-exp(-(l-g*pct_hisp-
                          b1*log(pop)-
                          b2*pop_male/pop-
                          b3*median_age-
                          b4*over_18/pop-
                          b5*over_65/pop-
                          b6*pct_female_hh-
                          b7*hh_size-
                          b8*pct_rental-
                          b9*log(pop_dens)-
                          b10*(loglight_tm1-log(pop)))))*
                (loglight_tm1-loglight_t1),
            control=nls.control(maxiter=100),
            data=df, start=list(l=s, g=s,b1=s, b2=2, b3=s, b4=s,
                                b5=s, b6=s, b7=s, b8=s, b9=s, b10=s))

summary(g1.c)


g3.c <- nls(g3 ~ (1-exp(-(l-g*pct_nonwhite-
                          b1*log(pop)-
                          b2*pop_male/pop-
                          b3*median_age-
                          b4*over_18/pop-
                          b5*over_65/pop-
                          b6*pct_female_hh-
                          b7*hh_size-
                          b8*pct_rental-
                          b9*log(pop_dens))*3))*
                (loglight_tm1-loglight_t1),
            control=nls.control(maxiter=100),
            data=df, start=list(l=.9, g=.9,
                                b1=.9, b2=.9, b3=.9, b4=.9,
                                b5=.9, b6=.9, b7=.9, b8=.9, b9=.9))
summary(g3.c)

g6.c <- nls(g6 ~ (1-exp(-(l-g*pct_nonwhite-
                          b1*log(pop)-
                          b2*pop_male/pop-
                          b3*median_age-
                          b4*over_18/pop-
                          b5*over_65/pop-
                          b6*pct_female_hh-
                          b7*hh_size-
                          b8*pct_rental-
                          b9*pop_dens)*6))*
                (loglight_tm1-loglight_t1),
            data=df1, start=list(l=.9, g=.9,
                                b1=.9, b2=.9, b3=.9, b4=.9,
                                b5=.9, b6=.9, b7=.9, b8=.9, b9=.9))
summary(g6.c)

g9.c <- nls(g10 ~ (1-exp(-(l-g*pct_nonwhite-
                          b1*log(pop)-
                          b2*pop_male/pop-
                          b3*median_age-
                          b4*over_18/pop-
                          b5*over_65/pop-
                          b6*pct_female_hh-
                          b7*hh_size-
                          b8*pct_rental-
                          b9*pop_dens)*9))*
                (loglight_tm1-loglight_t1),
            data=df1, start=list(l=.9, g=.9,
                                b1=.9, b2=.9, b3=.9, b4=.9,
                                b5=.9, b6=.9, b7=.9, b8=.9, b9=.9))
summary(g9.c)



### Detrend
### TBD
