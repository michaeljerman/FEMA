library(tidyverse)
library(lfe)
library(data.table)
library(stargazer)

fema.own <- fread("data/fema_owners.csv")
fema.rent <- fread("data/fema_renters.csv")

#### Homeowners

lm.list <- list()

lm.list[[1]] <- felm(
    pct_inspected ~ pct_hisp + pct_black + 
        female_households + pct_rental +
        median_age + pct_male |
        Disaster | 0 | Disaster, data=fema.own)

lm.list[[2]] <- felm(
    pct_damage ~ pct_hisp + pct_black + 
        female_households + pct_rental +
        median_age + pct_male |
        Disaster | 0 | Disaster, data=fema.own) 

fema.own.1 <- fema.own %>%
    filter(!is.na(pct_assist), pct_assist!=Inf)

lm.list[[3]] <- felm(
    pct_assist ~ pct_hisp + pct_black + 
        female_households + pct_rental +
        median_age + pct_male |
        Disaster | 0 | Disaster, data=fema.own.1)

stargazer(lm.list,
          out="figures/fema_regs.tex", 
          dep.var.labels.include=F,
          covariate.labels=c("\\%Hispanic/100", "\\%Black/100", 
                             "\\%Female-headed households/100", "\\%Rental/100",
                             "Median age", "\\%Male/100"),
          column.labels = c("Inspected",
                            "Damage reported",
                            "Grant received"),
          keep.stat=c("rsq", "n"),
          float=F)

coef <- lapply(lm.list, coefficients)

save(coef, file="femaregs.RData")

## Slides
stargazer(lm.list,
          out="figures/fema_regs_slides.tex", 
          dep.var.labels.include=F,
          keep = c("hisp", "black"),
          covariate.labels=c("\\%Hispanic/100", "\\%Black/100"),
          column.labels = c("Inspected",
                            "Damage reported",
                            "Grant received"),
          keep.stat=c("rsq", "n"),
          float=F)
