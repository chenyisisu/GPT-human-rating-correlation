library(readxl)

dat <- read_excel("C:/Users/zero_/Desktop/GPT_human/meta_correlation_moderator.xlsx")

library(metafor)

dat$z  <- 0.5 * log((1 + dat$r_value) / (1 - dat$r_value))
dat$vi <- 1 / (dat$Sample_n - 3)

dat$Study_ID  <- factor(dat$Study_ID)
dat$Effect_ID <- factor(dat$Effect_ID)

res_GPT_genre <- rma.mv(yi = z, V = vi, data = dat, 
                      mods = ~ GPT_version + Essay_genre, 
                      random = ~ 1 | Study_ID/Effect_ID, 
                      method = "REML")
summary(res_GPT_genre)

new_matrix <- rbind(
  c(0, 0), # 组1：GPT-3.5 + L1
  c(1, 0), # 组2：GPT-4/4o + L1
  c(0, 1), # 组3：GPT-3.5 + L2
  c(1, 1)  # 组4：GPT-4/4o + L2
)

# 一次性预测
pred_all <- predict(res_GPT_genre, newmods = new_matrix)

# 将 Z 值转换为 r 值并查看结果
results <- data.frame(
  Group = c("GPT-3.5 + argumentative", "GPT-4/4o + argumentative", "GPT-3.5 + others", "GPT-4/4o + others"),
  r_estimate = tanh(pred_all$pred),
  r_ci_lb = tanh(pred_all$ci.lb),
  r_ci_ub = tanh(pred_all$ci.ub)
)

print(results)

res_GPT_genre_rve <- robust(res_GPT_genre, cluster = dat$Study_ID, clubSandwich = TRUE)

summary(res_GPT_genre_rve)

new_matrix <- rbind(
  c(0, 0), # 组1：GPT-3.5 + L1
  c(1, 0), # 组2：GPT-4/4o + L1
  c(0, 1), # 组3：GPT-3.5 + L2
  c(1, 1)  # 组4：GPT-4/4o + L2
)

# 一次性预测
pred_all <- predict(res_GPT_genre_rve, newmods = new_matrix)

# 将 Z 值转换为 r 值并查看结果
results <- data.frame(
  Group = c("GPT-3.5 + argumentative", "GPT-4/4o + argumentative", "GPT-3.5 + others", "GPT-4/4o + others"),
  r_estimate = tanh(pred_all$pred),
  r_ci_lb = tanh(pred_all$ci.lb),
  r_ci_ub = tanh(pred_all$ci.ub)
)

print(results)

library(dplyr)

dat %>%
  group_by(GPT_version, Essay_genre) %>%
  summarise(
    k_effects = n(),               # 效应量个数
    k_studies = n_distinct(Study_ID), # 独立研究个数 (去重)
    n_total = sum(Sample_n, na.rm = TRUE) # 总样本量
  ) %>%
  print()