library(data.table)
library(tidyverse)
library(lfe)
library(stargazer)

dfl.f <- fread("data/loglight_growth_clean.csv") %>%
    filter(FEMA_tract==1)

lml <- list()

df.h <- dfl.f %>%
    filter(incidentType == "Hurricane")
lml[["h"]] <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                       I(`0`-`-1`) +
                       I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                       pct_over65 + pct_female_hh + pct_rented +
                       I(log(pop_dens)) |
                       factor(COUNTYFP):factor(dis_date) | 0 |
                       COUNTYFP, data=df.h)
summary(lmh)

df.ss <- dfl.f %>%
    filter(incidentType == "Severe Storm(s)")
lml[["ss"]] <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                        I(`0`-`-1`) +
                        I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                        pct_over65 + pct_female_hh + pct_rented +
                        I(log(pop_dens)) |
                        factor(COUNTYFP):factor(dis_date) | 0 |
                        COUNTYFP, data=df.ss)

df.f <- dfl.f %>%
    filter(incidentType == "Flood")
lml[["f"]] <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                       I(`0`-`-1`) +
                       I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                       pct_over65 + pct_female_hh + pct_rented +
                       I(log(pop_dens)) |
                       factor(COUNTYFP):factor(dis_date) | 0 |
                       COUNTYFP, data=df.f)

df.s <- dfl.f %>%
    filter(incidentType == "Snow")
lml[["s"]] <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                       I(`0`-`-1`) +
                       I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                       pct_over65 + pct_female_hh + pct_rented +
                       I(log(pop_dens)) |
                       factor(COUNTYFP):factor(dis_date) | 0 |
                       COUNTYFP, data=df.s)

df.is <- dfl.f %>%
    filter(incidentType == "Severe Ice Storm")
lml[["is"]] <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                        I(`0`-`-1`) +
                        I(log(pop)) + I(pop_male/pop) + median_age + pct_under18 +
                        pct_over65 + pct_female_hh + pct_rented +
                        I(log(pop_dens)) |
                        factor(COUNTYFP):factor(dis_date) | 0 |
                        COUNTYFP, data=df.is)

stargazer(lml,
          out="figures/dis_type.tex",
          dep.var.labels.include=F,
          column.labels=c("Hurricanes", "Severe Storms", "Floods",
                          "Snow", "Ice Storms"),
          keep = c("hisp", "black"),
          covariate.labels=c("Proportion Hispanic", "Proportion Black"),
          keep.stat=c("rsq", "n"),
          float=F)

coef.distype <- lapply(lml, coefficients)

save(coef.distype, file="data/disaster-type.RData")

## Slides
stargazer(lml,
          out="figures/dis_type_slides.tex",
          dep.var.labels.include=F,
          dep.var.caption="Disaster Type",
          column.labels=c("Hurricanes", "Severe Storms", "Floods",
                          "Snow", "Ice Storms"),
          keep = c("hisp", "black"),
          covariate.labels=c("\\%Hispanic/100", "\\%Black/100"),
          keep.stat=c("rsq", "n"),
          float=F)
