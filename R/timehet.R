library(data.table)
library(tidyverse)
library(lfe)
library(stargazer)

dfl.f <- fread("data/loglight_growth_clean.csv") %>%
    filter(FEMA_tract==1)

lml <- list()

lml[["30.c"]] <- felm(I(`3`-`0`) ~ pct_hisp + pct_black +
                          I(`0`-`-1`) +
                          I(log(pop)) + I(pop_male/pop) + median_age +
                          pct_under18 +
                          pct_over65 + pct_female_hh + pct_rented +
                          I(log(pop_dens)) |
                          factor(COUNTYFP):factor(dis_date) | 0 | COUNTYFP,
                      data=dfl.f)

lml[["63.c"]] <- felm(I(`6`-`3`) ~ pct_hisp + pct_black +
                          I(`3`-`-1`) +
                          I(log(pop)) + I(pop_male/pop) + median_age +
                          pct_under18 +
                          pct_over65 + pct_female_hh + pct_rented +
                          I(log(pop_dens)) |
                          factor(COUNTYFP):factor(dis_date) | 0 | COUNTYFP,
                      data=dfl.f)

lml[["96.c"]] <- felm(I(`9`-`6`) ~ pct_hisp + pct_black +
                          I(`6`-`-1`) +
                          I(log(pop)) + I(pop_male/pop) + median_age +
                          pct_under18 +
                          pct_over65 + pct_female_hh + pct_rented +
                          I(log(pop_dens)) |
                          factor(COUNTYFP):factor(dis_date) | 0 | COUNTYFP,
                      data=dfl.f)

lml[["129.c"]] <- felm(I(`12`-`9`) ~ pct_hisp + pct_black +
                           I(`9`-`-1`) +
                           I(log(pop)) + I(pop_male/pop) + median_age +
                           pct_under18 +
                           pct_over65 + pct_female_hh + pct_rented +
                           I(log(pop_dens)) |
                           factor(COUNTYFP):factor(dis_date) | 0 | COUNTYFP,
                       data=dfl.f)

stargazer(lml,
          out="figures/time_het.tex",
          dep.var.labels.include=F,
          column.labels=c("$y(3)-y(0)$", "$y(6)-y(3)$",
                          "$y(9)-y(6)$", "$y(12)-y(9)$"),
          keep = c("hisp", "black"),
          covariate.labels=c("Proportion Hispanic", "Proportion Black"),
          keep.stat=c("rsq", "n"),
          float=F)

coef.het <- lapply(lml, coefficients)

save(coef.het, file="data/timehet.RData")

stargazer(lml,
          out="figures/time_het_slides.tex",
          dep.var.labels.include=F,
          column.labels=c("$y(3)-y(0)$", "$y(6)-y(3)$",
                          "$y(9)-y(6)$", "$y(12)-y(9)$"),
          keep = c("hisp", "black"),
          covariate.labels=c("\\%Hispanic/100", "\\%Black/100"),
          keep.stat=c("rsq", "n"),
          float=F)
