library(readxl)
dat <- read_excel("C:/Users/zero_/Desktop/GPT_human/dataset/meta_correlation_moderator.xlsx")

library(metafor)

dat$z  <- 0.5 * log((1 + dat$r_value) / (1 - dat$r_value))
dat$vi <- 1 / (dat$Sample_n - 3)

dat$Study_ID  <- factor(dat$Study_ID)
dat$Effect_ID <- factor(dat$Effect_ID)

dat$Prompting_strategy <- factor(dat$Prompting_strategy, 
                                 levels = c("zero-shot", "zero-shot+CoT", "few-shot", "few-shot+CoT"))

res_prompt <- rma.mv(yi = z, V = vi, data = dat, 
                  mods = ~ Prompting_strategy, 
                  random = ~ 1 | Study_ID/Effect_ID, 
                  method = "REML"
)
summary(res_prompt)


new_mods <- rbind(
  c(0, 0, 0), # zero-shot 
  c(1, 0, 0), # zero-shot+CoT
  c(0, 1, 0), # few-shot
  c(0, 0, 1)  # few-shot+CoT
)

pred <- predict(res_prompt, newmods = new_mods)

r_pred <- tanh(pred$pred)
r_ci_lb <- tanh(pred$ci.lb)
r_ci_ub <- tanh(pred$ci.ub)

results <- data.frame(
  Prompt = levels(dat$Prompting_strategy),
  r = r_pred,
  CI_Lower = r_ci_lb,
  CI_Upper = r_ci_ub
)

print(results)


res_prompt_rve <- robust(res_prompt, cluster = dat$Study_ID, clubSandwich = TRUE)

summary(res_prompt_rve)


new_mods <- rbind(
  c(0, 0, 0), # zero-shot 
  c(1, 0, 0), # zero-shot+CoT
  c(0, 1, 0), # few-shot
  c(0, 0, 1)  # few-shot+CoT
)

pred <- predict(res_prompt_rve, newmods = new_mods)

r_pred <- tanh(pred$pred)
r_ci_lb <- tanh(pred$ci.lb)
r_ci_ub <- tanh(pred$ci.ub)

results <- data.frame(
  Prompt = levels(dat$Prompting_strategy),
  r = r_pred,
  CI_Lower = r_ci_lb,
  CI_Upper = r_ci_ub
)

print(results)


table(dat$Prompting_strategy)

table(unique(dat[, c("Study_ID", "Prompting_strategy")])$Prompting_strategy)