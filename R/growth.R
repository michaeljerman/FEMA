library(tidyverse)
library(lfe)
library(lubridate)
library(data.table)



df <- fread("data/growth.csv") %>%
    mutate(zero_minus_one = `0` - `-1`,
           one_minus_one = `1` - `-1`,
           g1 = `2` - `1`,
           g3 = `4` - `1`,
           g6 = `7` - `1`,
           g9 = `10`, `1`,
           g12 = `13`, `1`,
           tau0 = `1`,
           tau1 = `2`,
           tau3 = `4`,
           tau6 = `7`,
           tau9 = `10`,
           tau12 = `13`)


### Baseline
g1 <- nls(g1 ~ (1-exp(-(b0-b1*pct_nonwhite)))*
              (-tau0),
            data=df, start=list(b0=0, b1=0))
summary(g1)

g3 <- nls(g3 ~ (1-exp(-(b0-b1*pct_nonwhite)*3))*
              (-tau0),
            data=df, start=list(b0=0, b1=0))
summary(g3)

g12 <- nls(g12 ~ (1-exp(-(b0-b1*pct_nonwhite)*12))*
              (-tau0),
            data=df, start=list(b0=0, b1=0))
summary(g12)


### By race
g1.r <- nls(g1 ~ (1-exp(-(b0-b1*pct_black-b2*pct_hisp)))*
              (-tau0),
            data=df, start=list(b0=0, b1=0, b2=0))
summary(g1.r)

g3.r <- nls(g3 ~ (1-exp(-(b0-b1*pct_black-b2*pct_hisp)*3))*
              (-tau0),
            data=df, start=list(b0=0, b1=0, b2=0))
summary(g3.r)

g12.r <- nls(g12 ~ (1-exp(-(b0-b1*pct_black-b2*pct_hisp)*12))*
              (-tau0),
            data=df, start=list(b0=0, b1=0, b2=0))
summary(g12.r)

### Controls
s <- 0.0

g1.c <- nls(g1 ~ (1-exp(-(b0-b1*pct_black-b2*pct_hisp-
                          b3*pct_under18-b4*pct_over65-
                          b5*pct_female_hh-b6*pct_rented-
                          b7*log(pop_dens))))*
              (-tau0),
            data=df, start=list(b0=0, b1=0, b2=0, b3=s, b4=s,
                                b5=s, b6=s, b7=s))
summary(g1.c)

g3.c <- nls(g3 ~ (1-exp(-(b0-b1*pct_black-b2*pct_hisp-
                          b3*pct_under18-b4*pct_over65-
                          b5*pct_female_hh-b6*pct_rented-
                          b7*log(pop_dens))*3))*
              (-tau0),
            data=df, start=list(b0=0, b1=0, b2=0, b3=s, b4=s,
                                b5=s, b6=s, b7=s))
summary(g3.c)

g12.c <- nls(g12 ~ (1-exp(-(b0-b1*pct_black-b2*pct_hisp-
                          b3*pct_under18-b4*pct_over65-
                          b5*pct_female_hh-b6*pct_rented-
                          b7*log(pop_dens))*12))*
              (-tau0),
            data=df, start=list(b0=0, b1=0, b2=0, b3=s, b4=s,
                                b5=s, b6=s, b7=s))
summary(g12.c)

### storm by county FE
df1 <- df %>%
    select(g1, pct_black, pct_hisp,
           pct_under18, pct_over65, pct_female_hh,
           pct_rented, pop_dens, COUNTYFP, title, tau0) %>%
    drop_na() 

lm <- felm(g1~pct_black+pct_hisp+pct_under18+pct_over65+
               pct_female_hh+pct_rented + I(log(pop_dens)) |
               factor(COUNTYFP):factor(title), data=df1)

mm <- as.data.frame(model.matrix(lm))
colnames(mm)[7] <- "pop_dens"
mm$g1 <- df1$g1
mm$tau0 <- df1$tau0

g1.fe <- nls(g1 ~ (1-exp(-(b0-b1*pct_black-b2*pct_hisp-
                          b3*pct_under18-b4*pct_over65-
                          b5*pct_female_hh-b6*pct_rented-
                          b7*pop_dens)))*
              (-tau0),
            data=mm, start=list(b0=0, b1=0, b2=0, b3=s, b4=s,
                                 b5=s, b6=s, b7=s))

summary(g1.fe)


df3 <- df %>%
    select(g3, pct_black, pct_hisp,
           pct_under18, pct_over65, pct_female_hh,
           pct_rented, pop_dens, COUNTYFP, title, tau0) %>%
    drop_na() 

lm3 <- felm(g3~pct_black+pct_hisp+pct_under18+pct_over65+
               pct_female_hh+pct_rented + I(log(pop_dens)) |
               factor(COUNTYFP):factor(title), data=df3)

mm3 <- as.data.frame(model.matrix(lm3))
colnames(mm3)[7] <- "pop_dens"
mm3$g3 <- df3$g3
mm3$tau0 <- df3$tau0

g3.fe <- nls(g3 ~ (1-exp(-(b0-b1*pct_black-b2*pct_hisp-
                          b3*pct_under18-b4*pct_over65-
                          b5*pct_female_hh-b6*pct_rented-
                          b7*pop_dens)))*
              (-tau0),
            data=mm3, start=list(b0=0, b1=0, b2=0, b3=s, b4=s,
                                 b5=s, b6=s, b7=s))

summary(g3.fe)


df12 <- df %>%
    select(g12, pct_black, pct_hisp,
           pct_under18, pct_over65, pct_female_hh,
           pct_rented, pop_dens, COUNTYFP, title, tau0) %>%
    drop_na() 

lm12 <- felm(g12~pct_black+pct_hisp+pct_under18+pct_over65+
               pct_female_hh+pct_rented + I(log(pop_dens)) |
               factor(COUNTYFP):factor(title), data=df12)

mm12 <- as.data.frame(model.matrix(lm12))
colnames(mm12)[7] <- "pop_dens"
mm12$g12 <- df12$g12
mm12$tau0 <- df12$tau0

g12.fe <- nls(g12 ~ (1-exp(-(b0-b1*pct_black-b2*pct_hisp-
                          b3*pct_under18-b4*pct_over65-
                          b5*pct_female_hh-b6*pct_rented-
                          b7*pop_dens)))*
              (-tau0),
            data=mm12, start=list(b0=0, b1=0, b2=0, b3=s, b4=s,
                                 b5=s, b6=s, b7=s))

summary(g12.fe)
