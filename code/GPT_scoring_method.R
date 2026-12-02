library(readxl)

dat <- read_excel("C:/Users/zero_/Desktop/GPT_human/meta_correlation_moderator.xlsx")

library(metafor)

dat$z  <- 0.5 * log((1 + dat$r_value) / (1 - dat$r_value))
dat$vi <- 1 / (dat$Sample_n - 3)

dat$Study_ID  <- factor(dat$Study_ID)
dat$Effect_ID <- factor(dat$Effect_ID)

dat_scoring <- subset(dat, Scoring_method != "composite")

dat_scoring$Scoring_method <- factor(dat_scoring$Scoring_method, 
                                    levels = c("holistic", "analytic"))


res_GPT_scoring <- rma.mv(yi = z, V = vi, data = dat_scoring, 
                      mods = ~ GPT_version + Scoring_method, 
                      random = ~ 1 | Study_ID/Effect_ID, 
                      method = "REML")

summary(res_GPT_scoring)

new_matrix <- rbind(
  c(0, 0), # 组1：GPT-3.5 + L1
  c(1, 0), # 组2：GPT-4/4o + L1
  c(0, 1), # 组3：GPT-3.5 + L2
  c(1, 1)  # 组4：GPT-4/4o + L2
)

# 一次性预测
pred_all <- predict(res_GPT_scoring, newmods = new_matrix)

# 将 Z 值转换为 r 值并查看结果
results <- data.frame(
  Group = c("GPT-3.5 + holistic", "GPT-4/4o + holistic", "GPT-3.5 + analytic", "GPT-4/4o + analytic"),
  r_estimate = tanh(pred_all$pred),
  r_ci_lb = tanh(pred_all$ci.lb),
  r_ci_ub = tanh(pred_all$ci.ub)
)

print(results)

res_GPT_scoring_rve <- robust(res_GPT_scoring, cluster = dat_scoring$Study_ID, clubSandwich = TRUE)

summary(res_GPT_scoring_rve)

new_matrix <- rbind(
  c(0, 0), # 组1：GPT-3.5 + L1
  c(1, 0), # 组2：GPT-4/4o + L1
  c(0, 1), # 组3：GPT-3.5 + L2
  c(1, 1)  # 组4：GPT-4/4o + L2
)

# 一次性预测
pred_all <- predict(res_GPT_scoring_rve, newmods = new_matrix)

# 将 Z 值转换为 r 值并查看结果
results <- data.frame(
  Group = c("GPT-3.5 + holistic", "GPT-4/4o + holistic", "GPT-3.5 + analytic", "GPT-4/4o + analytic"),
  r_estimate = tanh(pred_all$pred),
  r_ci_lb = tanh(pred_all$ci.lb),
  r_ci_ub = tanh(pred_all$ci.ub)
)

print(results)

library(dplyr)

dat_scoring %>%
  group_by(GPT_version, Scoring_method) %>%
  summarise(
    k_effects = n(),               # 效应量个数
    k_studies = n_distinct(Study_ID), # 独立研究个数 (去重)
    n_total = sum(Sample_n, na.rm = TRUE) # 总样本量
  ) %>%
  print()
