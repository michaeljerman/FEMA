library(tidyverse)
library(lfe)
library(lubridate)
library(data.table)


df <- fread("viirs_tract_fema.csv",
               colClasses=c("GEOID10"="character",
                            "STATEFP" = "character",
                            "COUNTYFP" = "character")) 

g.samp <- sample(unique(df$GEOID10), 1000)

df1 <- df %>%
    ## filter(GEOID10 %in% g.samp, light > 0) %>%
    filter(light > 0) %>%
    mutate(dis = as.numeric(!is.na(incidentType)),
           date = as.Date(date)) %>% 
    group_by(GEOID10) %>%
    mutate(dis_tract = max(dis)) %>% 
    ungroup() %>%
    filter(dis_tract == 1) %>%
    group_by(GEOID10) %>% 
    mutate(dis_date = max(date[dis == T]),
           month = as.factor(month(date)),
           year = as.factor(year(date)),
           tau = (interval(dis_date, date) %/% months(1)),
           loglight = log(light),
           loglight_tm1 = ifelse(length(loglight[tau==-1])>0,
                                 loglight[tau==-1], NA),
           loglight_t0 = ifelse(length(loglight[tau==0])>0,
                                loglight[tau==0], NA),
           loglight_t1 = ifelse(length(loglight[tau==1])>0,
                                loglight[tau==1], NA),
           loglight_t2 = ifelse(length(loglight[tau==2])>0,
                                loglight[tau==2], NA),
           loglight_t3 = ifelse(length(loglight[tau==3])>0,
                                loglight[tau==3], NA),
           loglight_t4 = ifelse(length(loglight[tau==4])>0,
                                loglight[tau==4], NA),
           loglight_t5 = ifelse(length(loglight[tau==5])>0,
                                loglight[tau==5], NA),
           loglight_t6 = ifelse(length(loglight[tau==6])>0,
                                loglight[tau==6], NA),
           loglight_t7 = ifelse(length(loglight[tau==7])>0,
                                loglight[tau==7], NA),
           loglight_t8 = ifelse(length(loglight[tau==8])>0,
                                loglight[tau==8], NA),
           loglight_t9 = ifelse(length(loglight[tau==9])>0,
                                loglight[tau==9], NA),
           loglight_t10 = ifelse(length(loglight[tau==10])>0,
                                 loglight[tau==10], NA),
           loglight_t11 = ifelse(length(loglight[tau==11])>0,
                                 loglight[tau==11], NA)) %>%
    ungroup() %>%
    mutate(g1 = loglight_t2 - loglight_t1,
           g2 = loglight_t3 - loglight_t1,
           g3 = loglight_t4 - loglight_t1,
           g4 = loglight_t5 - loglight_t1,
           g5 = loglight_t6 - loglight_t1,
           g6 = loglight_t7 - loglight_t1,
           g7 = loglight_t8 - loglight_t1,
           g8 = loglight_t9 - loglight_t1,
           g9 = loglight_t10 - loglight_t1,
           g10 = loglight_t11 - loglight_t1) %>% 
    group_by(GEOID10) %>%
    summarize(g1 = mean(g1),
              g2 = mean(g2),
              g3 = mean(g3),
              g4 = mean(g4),
              g5 = mean(g5),
              g6 = mean(g6),
              g7 = mean(g7),
              g8 = mean(g8),
              g9 = mean(g9),
              g10 = mean(g10),
              loglight_tm1 = mean(loglight_tm1),
              loglight_t1 = mean(loglight_t1),
              pct_black = mean(pop_black/pop),
              pct_hisp = mean(pop_hispanic/pop),
              pct_nonwhite = mean(1-pop_white_nonhisp/pop),
              pct_asian = mean(pop_asian/pop),
              pop = mean(pop))
              
fwrite(df1, "growth.csv")

lm1 <- felm(g1 ~ loglight_t1 + loglight_t1:pct_nonwhite, data=df1)
summary(lm1)

lm2 <- felm(g1 ~ loglight_tm1 + loglight_t1 + loglight_t1:pct_nonwhite, data=df1)
summary(lm2)

lm3 <- felm(g1 ~ 0 + loglight_tm1 + loglight_t1 + loglight_t1:pct_nonwhite, data=df1)
summary(lm3)

lm4 <- felm(g2 ~ 0 + loglight_tm1 + loglight_t1 + loglight_t1:pct_nonwhite, data=df1)
summary(lm4)

lm5 <- felm(g3 ~ 0 + loglight_tm1 + loglight_t1 + loglight_t1:pct_nonwhite, data=df1)
summary(lm5)

lm6 <- felm(g4 ~ 0 + loglight_tm1 + loglight_t1 + loglight_t1:pct_nonwhite, data=df1)
summary(lm6)

lm7 <- felm(g5 ~ 0 + loglight_tm1 + loglight_t1 + loglight_t1:pct_nonwhite, data=df1)
summary(lm7)

lm8 <- felm(g6 ~ 0 + loglight_tm1 + loglight_t1 + loglight_t1:pct_nonwhite, data=df1)
summary(lm8)


