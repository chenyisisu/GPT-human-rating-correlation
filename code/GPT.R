
library(readxl)
dat <- read_excel("C:/Users/zero_/Desktop/GPT_human/dataset/meta_correlation_overall.xlsx")

library(metafor)

dat$z  <- 0.5 * log((1 + dat$r_value) / (1 - dat$r_value))
dat$vi <- 1 / (dat$Sample_n - 3)

dat$Study_ID  <- factor(dat$Study_ID)
dat$Effect_ID <- factor(dat$Effect_ID)

res_gpt <- rma.mv(yi = z, V = vi, data = dat, 
                  mods = ~ GPT_version, 
                  random = ~ 1 | Study_ID/Effect_ID, 
                  method = "REML"
                 )
summary(res_gpt)

pred <- predict(res_gpt, newmods = c(1,0))  # (0,0)  (0,1)
r_pred <- tanh(pred$pred)
r_ci_lb <- tanh(pred$ci.lb)
r_ci_ub <- tanh(pred$ci.ub)

r_pred; r_ci_lb; r_ci_ub


library(multcomp)

tukey_mat <- contrMat(rep(1, 3), type = "Tukey")

summary(glht(res_gpt, linfct = tukey_mat)) 


res_gpt_rve <- robust(res_gpt, cluster = dat$Study_ID, clubSandwich = TRUE)

summary(res_gpt_rve)