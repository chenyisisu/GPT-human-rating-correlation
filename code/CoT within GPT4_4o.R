library(readxl)  

dat <- read_excel("C:/Users/zero_/Desktop/GPT_human/meta_correlation_moderator.xlsx")

library("dplyr")

dat <- dat %>%
  rename(
    Study_ID = Study_ID,
    Effect_ID = Effect_ID,
    r        = r_value,
    GPT      = GPT_version,
    Prompt   = Prompting_strategy,
    n        = Sample_n
  )

dat_new <- subset(dat, GPT %in% c("GPT-4/4o"))

dat_new$Prompt <- factor(
  dat_new$Prompt,
  levels = c("zero-shot", "zero-shot+CoT", "few-shot", "few-shot+CoT")
)

library(metafor)

dat_new <- escalc(measure = "ZCOR", ri = r, ni = n, data = dat_new)

res_prompt <- rma.mv(
  yi = yi, V = vi,
  mods = ~ Prompt,
  random = ~ 1 | Study_ID/Effect_ID,
  data = dat_new,
  method = "REML"
 )

summary(res_prompt)


new_matrix <- rbind(
  c(0, 0, 0),
  c(1, 0, 0), 
  c(0, 1, 0), 
  c(0, 0, 1)  
)

pred_all <- predict(res_prompt, newmods = new_matrix)

results <- data.frame(
  Group = c("Zero_shot", "Zero_shot + CoT", "Few-shot", "Few_shot + CoT"),
  r_estimate = tanh(pred_all$pred),
  r_ci_lb = tanh(pred_all$ci.lb),
  r_ci_ub = tanh(pred_all$ci.ub)
)

print(results)


res_prompt_rve <- robust(res_prompt, cluster = dat_new$Study_ID, clubSandwich = TRUE)

summary(res_prompt_rve)


pred_all <- predict(res_prompt_rve, newmods = new_matrix)

results <- data.frame(
  Group = c("Zero_shot", "Zero_shot + CoT", "Few-shot", "Few_shot + CoT"),
  r_estimate = tanh(pred_all$pred),
  r_ci_lb = tanh(pred_all$ci.lb),
  r_ci_ub = tanh(pred_all$ci.ub)
)

print(results)