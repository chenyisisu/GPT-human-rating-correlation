library(readxl)

dat <- read_excel("C:/Users/zero_/Desktop/GPT_human/meta_correlation_moderator.xlsx")

library(metafor)

dat$z  <- 0.5 * log((1 + dat$r_value) / (1 - dat$r_value))
dat$vi <- 1 / (dat$Sample_n - 3)

dat$Study_ID  <- factor(dat$Study_ID)
dat$Effect_ID <- factor(dat$Effect_ID)

dat_dim <- subset(dat, !is.na(Scoring_dimension))


dat_dim$Scoring_dimension <- factor(dat_dim$Scoring_dimension, 
                                    levels = c("content", "organization", "language"))


res_GPT_dim <- rma.mv(yi = z, V = vi, data = dat_dim, 
                       mods = ~ GPT_version + Scoring_dimension, 
                       random = ~ 1 | Study_ID/Effect_ID, 
                       method = "REML")
summary(res_GPT_dim)


new_matrix <- rbind(
  c(0, 0, 0), # 组1: GPT-3.5 + 小样本 (参照组)
  c(1, 0, 0), # 组2: GPT-4/4o + 小样本
  c(0, 1, 0), # 组3: GPT-3.5 + 中样本
  c(1, 1, 0), # 组4: GPT-4/4o + 中样本 
  c(0, 0, 1), # 组5: GPT-3.5 + 大样本
  c(1, 0, 1)  # 组6: GPT-4/4o + 大样本 
)

pred_all <- predict(res_GPT_dim, newmods = new_matrix)

# 将 Z 值转换为 r 值并查看结果
results <- data.frame(
  Group = c(
    "GPT-3.5 + content", 
    "GPT-4/4o + content", 
    "GPT-3.5 + org", 
    "GPT-4/4o + org", 
    "GPT-3.5 + lan", 
    "GPT-4/4o + lan"
  ),
  r_estimate = tanh(pred_all$pred),
  r_ci_lb = tanh(pred_all$ci.lb),
  r_ci_ub = tanh(pred_all$ci.ub)
)

print(results)

res_GPT_dim_rve <- robust(res_GPT_dim, cluster = dat$Study_ID, clubSandwich = TRUE)

summary(res_GPT_dim_rve)

new_matrix <- rbind(
  c(0, 0, 0), # 组1: GPT-3.5 + 小样本 (参照组)
  c(1, 0, 0), # 组2: GPT-4/4o + 小样本
  c(0, 1, 0), # 组3: GPT-3.5 + 中样本
  c(1, 1, 0), # 组4: GPT-4/4o + 中样本 
  c(0, 0, 1), # 组5: GPT-3.5 + 大样本
  c(1, 0, 1)  # 组6: GPT-4/4o + 大样本 
)

pred_all <- predict(res_GPT_dim_rve, newmods = new_matrix)

results <- data.frame(
  Group = c(
    "GPT-3.5 + content", 
    "GPT-4/4o + content", 
    "GPT-3.5 + org", 
    "GPT-4/4o + org", 
    "GPT-3.5 + lan", 
    "GPT-4/4o + lan"
  ),
  r_estimate = tanh(pred_all$pred),
  r_ci_lb = tanh(pred_all$ci.lb),
  r_ci_ub = tanh(pred_all$ci.ub)
)

print(results)

library(dplyr)

dat_dim %>%
  group_by(GPT_version, Scoring_dimension) %>%
  summarise(
    k_effects = n(),               # 效应量个数
    k_studies = n_distinct(Study_ID), # 独立研究个数 (去重)
    n_total = sum(Sample_n, na.rm = TRUE) # 总样本量
  ) %>%
  print()