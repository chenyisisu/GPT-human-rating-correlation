library(readxl)  
dat <- read_excel("C:/Users/zero_/Desktop/GPT_human/datasemeta_correlation_moderator.xlsx")

install.packages("dplyr")
library(dplyr) 

dat <- dat %>%
  rename(
    Study_ID = Study_ID,
    Effect_ID = Effect_ID,
    r        = r_value,
    GPT      = GPT_version,
    Prompt   = Prompting_strategy,
    n        = Sample_n
  )

dat_new <- subset(dat, Prompt %in% c("zero-shot", "few-shot"))

dat_new$GPT <- factor(dat_new$GPT, levels = c("GPT-3.5", "GPT-4/4o"))
dat_new$Prompt <- factor(
  dat_new$Prompt,
  levels = c("zero-shot", "few-shot"))

library(metafor)

dat_new <- escalc(measure = "ZCOR", ri = r, ni = n, data = dat_new)

res_GPT_prompt <- rma.mv(
  yi = yi, V = vi,
  mods = ~ GPT + Prompt,
  random = ~ 1 | Study_ID/Effect_ID,
  data = dat_new,
  method = "REML"
  )

summary(res_GPT_prompt)


new_matrix <- rbind(
  c(0, 0), # 组1：GPT-3.5 + Zero-shot
  c(1, 0), # 组2：GPT-4/4o + Zero-shot
  c(0, 1), # 组3：GPT-3.5 + Few-shot
  c(1, 1)  # 组4：GPT-4/4o + Few-shot
)

pred_all <- predict(res_GPT_prompt, newmods = new_matrix)

results <- data.frame(
  Group = c("GPT-3.5 + Zero_shot", "GPT-4/4o + Zero_shot", "GPT-3.5 + Few-shot", "GPT-4/4o + Few_shot"),
  r_estimate = tanh(pred_all$pred),
  r_ci_lb = tanh(pred_all$ci.lb),
  r_ci_ub = tanh(pred_all$ci.ub)
)

print(results)


res_GPT_prompt_rve <- robust(res_GPT_prompt, cluster = dat_new$Study_ID, clubSandwich = TRUE)

summary(res_GPT_prompt_rve)


new_matrix <- rbind(
  c(0, 0), 
  c(1, 0), 
  c(0, 1), 
  c(1, 1)  
)

pred_all <- predict(res_GPT_prompt_rve, newmods = new_matrix)

results <- data.frame(
  Group = c("GPT-3.5 + Zero_shot", "GPT-4/4o + Zero_shot", "GPT-3.5 + Few-shot", "GPT-4/4o + Few_shot"),
  r_estimate = tanh(pred_all$pred),
  r_ci_lb = tanh(pred_all$ci.lb),
  r_ci_ub = tanh(pred_all$ci.ub)
)

print(results)

