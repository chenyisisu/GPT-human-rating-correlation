library(readxl)
dat <- read_excel("C:/Users/zero_/Desktop/GPT_human/dataset/meta_correlation_overall.xlsx")

install.packages("metafor")
library(metafor)

dat$z  <- 0.5 * log((1 + dat$r_value) / (1 - dat$r_value))
dat$vi <- 1 / (dat$Sample_n - 3)

dat$Study_ID  <- factor(dat$Study_ID)
dat$Effect_ID <- factor(dat$Effect_ID)

res <- rma.mv(
  yi   = z,           
  V    = vi,               
  data = dat,
  random = ~ 1 | Study_ID/Effect_ID,  
  method = "REML"
 )   

summary(res)

predict(res, transf = tanh)


W <- diag(1/dat$vi)
X <- model.matrix(res)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
100 * sum(res$sigma2) / (sum(res$sigma2) + (res$k - res$p) / sum(diag(P)))


tau2_level3 <- res$sigma2[1] 
tau2_level2 <- res$sigma2[2] 
tau2_total  <- sum(res$sigma2) 

I2_level3 <- 100 * tau2_level3 / tau2_total
I2_level2 <- 100 * tau2_level2 / tau2_total

cat("Level 3 (Study_ID) 的 I^2 =", round(I2_level3, 2), "%\n")
cat("Level 2 (Effect_ID) 的 I^2 =", round(I2_level2, 2), "%\n")


#funnel plot
png(filename = "C:/Users/zero_/Desktop/GPT_human/funnel_plot_shaded.png",
    width = 2000, height = 1600, res = 300)

real_r <- transf.ztor(dat$z)         
real_se <- sqrt(dat$vi)              
pooled_z <- as.numeric(coef(res))     
pooled_r <- transf.ztor(pooled_z)     

funnel(x = real_r, 
       sei = real_se, 
       level = c(90, 95, 99),
       shade = c("white", "gray", "darkgray"), 
       refline = pooled_r,                     
       xlim = c(-0.2, 1.2),                   
       ylim = c(max(real_se) + 0.02, 0),       
       xlab = "Correlation Coefficient (r)", 
       ylab = "Standard Error",
       main = "Three-level Funnel Plot for Publication Bias", 
       type = "n")

points(x = real_r, 
       y = real_se, 
       pch = 16,    
       cex = 1.2)   

dev.off()


#Egger's test
library(clubSandwich)

dat$se <- sqrt(dat$vi)

res_egger <- rma.mv(yi = z, 
                           V = vi,
                           mods = ~ se, 
                           random = ~ 1 | Study_ID/Effect_ID, 
                           data = dat, 
                           method = "REML")

summary(res_egger)


#leave-one-out
unique_studies <- unique(dat$Study_ID)

results_z <- numeric(length(unique_studies)) 
results_r <- numeric(length(unique_studies)) 

for (i in 1:length(unique_studies)) {
    dat_temp <- dat[dat$Study_ID != unique_studies[i], ]
  
  
  res_temp <- rma.mv(
    yi = z, 
    V = vi, 
    random = ~ 1 | Study_ID/Effect_ID, 
    data = dat_temp, 
    method = "REML"
    )
  
    results_z[i] <- as.numeric(res_temp$beta)
  
    results_r[i] <- tanh(results_z[i])
}

print(results_r)

summary(results_r)