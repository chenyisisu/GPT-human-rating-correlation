library(readxl)
dat <- read_excel("C:/Users/zero_/Desktop/GPT_human/dataset/meta_correlation_access.xlsx")

library(metafor)

dat$z  <- 0.5 * log((1 + dat$r_value) / (1 - dat$r_value))
dat$vi <- 1 / (dat$Sample_n - 3)

dat$Study_ID  <- factor(dat$Study_ID)
dat$Effect_ID <- factor(dat$Effect_ID)

res_access <- rma.mv(yi = z, V = vi, data = dat, 
                   mods = ~ Access_mode, 
                   random = ~ 1 | Study_ID/Effect_ID, 
                   method = "REML"
)
summary(res_access)

res_access_rve <- robust(res_access, cluster = dat$Study_ID, clubSandwich = TRUE)

summary(res_access_rve)