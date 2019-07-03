library(data.table)
library(tidyverse)
library(lfe)
library(stargazer)

df <- fread("data/loglight_growth_clean.csv")

dfl.f  <- df %>%
    filter(FEMA_tract==1)

dfl.f.3 <- df %>%
    filter(FEMA_tract==1) %>%
    mutate(growth=`3`-`0`)

lml <- list()

lml[["30"]] <- felm(growth ~ pct_hisp + pct_black +
                        I(`0`-`-1`) |
                        factor(COUNTYFP):factor(dis_date) | 0 |
                        COUNTYFP, data=dfl.f.3)

lml[["30.c"]] <- felm(growth ~ pct_hisp + pct_black +
                          I(`0`-`-1`) +
                          I(log(pop)) + I(pop_male/pop) + median_age +
                          pct_under18 + pct_over65 + pct_female_hh +
                          pct_rented + I(log(pop_dens)) |
                          factor(COUNTYFP):factor(dis_date) | 0 |
                          COUNTYFP, data=dfl.f.3)

dfl.f.6 <- df %>%
    filter(FEMA_tract==1) %>%
    mutate(growth=`6`-`0`)

lml[["60"]] <- felm(growth ~ pct_hisp + pct_black +
                        I(`0`-`-1`) |
                        factor(COUNTYFP):factor(dis_date) | 0 |
                        COUNTYFP, data=dfl.f.6)                 

lml[["60.c"]] <- felm(growth ~ pct_hisp + pct_black +
                          I(`0`-`-1`) +
                          I(log(pop)) + I(pop_male/pop) + median_age +
                          pct_under18 +
                          pct_over65 + pct_female_hh + pct_rented +
                          I(log(pop_dens)) |
                          factor(COUNTYFP):factor(dis_date) | 0 |
                          COUNTYFP, data=dfl.f.6)

dfl.f.9 <- df %>%
    filter(FEMA_tract==1) %>%
    mutate(growth=`9`-`0`)

## lml[["90"]] <- felm(growth ~ pct_hisp + pct_black +
##                         I(`0`-`-1`) |
##                         factor(COUNTYFP):factor(dis_date) | 0 |
##                         COUNTYFP, data=dfl.f.9)                 

## lml[["90.c"]] <- felm(growth ~ pct_hisp + pct_black +
##                           I(`0`-`-1`) +
##                           I(log(pop)) + I(pop_male/pop) + median_age +
##                           pct_under18 +
##                           pct_over65 + pct_female_hh + pct_rented +
##                           I(log(pop_dens)) |
##                           factor(COUNTYFP):factor(dis_date) | 0 |
##                           COUNTYFP, data=dfl.f.9)

dfl.f.12 <- df %>%
    filter(FEMA_tract==1) %>%
    mutate(growth=`12`-`0`)

lml[["120"]] <- felm(growth ~ pct_hisp + pct_black +
                         I(`0`-`-1`) |
                         factor(COUNTYFP):factor(dis_date) | 0 | COUNTYFP,
                     data=dfl.f.12)

lml[["120.c"]] <- felm(growth ~ pct_hisp + pct_black +
                           I(`0`-`-1`) +
                           I(log(pop)) + I(pop_male/pop) + median_age +
                           pct_under18 +
                           pct_over65 + pct_female_hh + pct_rented +
                           I(log(pop_dens)) |
                           factor(COUNTYFP):factor(dis_date) | 0 | COUNTYFP,
                       data=dfl.f.12)

stargazer(lml,
          out="figures/within_county.tex",
          dep.var.labels.include=F,
          column.labels=c(rep("$y(3)-y(0)$",2), rep("$y(6)-y(0)$",2),
                          rep("$y(12)-y(0)$",2)),
          covariate.labels=c("Proportion Hispanic", "Proportion Black",
                             "$y(0)-y(-1)$", "Population (log)",
                             "(Male pop)/pop", "Median age",
                             "Proportion under 18", "Proportion over 65",
                             "(Female headed hh)/hh",
                             "Proportion rentals",
                             "Population density (log)"),
          keep.stat=c("rsq", "n"),
          float=F, no.space=T)

coef <- lapply(lml, coefficients)

save(coef, file="data/within-county.RData")



## Slides
stargazer(lml[c(2,4,6)],
          out="figures/within_county_slides.tex",
          keep=c("hisp", "black"),
          dep.var.labels.include=F,
          column.labels=c(rep("$y(3)-y(0)$",1), rep("$y(6)-y(0)$",1),
                          rep("$y(12)-y(0)$",2)),
          covariate.labels=c("\\%Hispanic/100", "\\%Black/100"),
          keep.stat=c("rsq", "n"),
          float=F)
