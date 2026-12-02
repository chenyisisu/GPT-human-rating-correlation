library(readxl)
dat <- read_excel("C:/Users/zero_/Desktop/GPT_human/dataset/meta_correlation_moderator.xlsx")

library(metafor)

dat$z  <- 0.5 * log((1 + dat$r_value) / (1 - dat$r_value))
dat$vi <- 1 / (dat$Sample_n - 3)

dat$Study_ID  <- factor(dat$Study_ID)
dat$Effect_ID <- factor(dat$Effect_ID)

dat_dim <- subset(dat, !is.na(Scoring_dimension))

dat_dim$Scoring_dimension <- factor(dat_dim$Scoring_dimension, 
                                    levels = c("content", "organization", "language"))

res_dim <- rma.mv(yi = z, V = vi, data = dat_dim, 
                  mods = ~ Scoring_dimension, 
                  random = ~ 1 | Study_ID/Effect_ID, 
                  method = "REML")

summary(res_dim)

res_dim_rve <- robust(res_dim, cluster = dat_dim$Study_ID, clubSandwich = TRUE)

summary(res_dim_rve)