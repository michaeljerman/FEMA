library(tidyverse)
library(data.table)
library(lfe)

df <- fread("data/big_files/hurricane_tau.csv")

lm <- felm(log(light) ~ 0 | GEOID10, data=df)

df.tau <- df %>%
    mutate(resid = lm$residuals) %>%
    group_by(tau) %>%
    summarize(mean = mean(resid))
