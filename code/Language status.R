library(readxl)
dat <- read_excel("C:/Users/zero_/Desktop/GPT_human/dataset/meta_correlation_moderator.xlsx")

library(metafor)

dat$z  <- 0.5 * log((1 + dat$r_value) / (1 - dat$r_value))
dat$vi <- 1 / (dat$Sample_n - 3)

dat$Study_ID  <- factor(dat$Study_ID)
dat$Effect_ID <- factor(dat$Effect_ID)

dat_lan <- subset(dat, Language_status != "mixed")

dat_lan$Language_status <- factor(dat_lan$Language_status)

res_lan <- rma.mv(yi = z, V = vi, data = dat_lan, 
                  mods = ~ Language_status, 
                  random = ~ 1 | Study_ID/Effect_ID, 
                  method = "REML"
)

summary(res_lan)


res_lan_rve <- robust(res_lan, cluster = dat_lan$Study_ID, clubSandwich = TRUE)

summary(res_lan_rve)