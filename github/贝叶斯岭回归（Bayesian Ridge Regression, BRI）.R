install.packages("rstanarm")
install.packages("bayesplot")
install.packages("rstan")
install.packages("rjags")
#体重和DE之间的关系
library(lme4)
library(lmerTest) # 提供混合效应模型的显著性检验
library(ggplot2)
library(readxl)
library(performance)
library(rstanarm)
library(rjags)
library(gridExtra) # 用于排版多个图形
rm(list = ls())
# 假设数据存储在dataframe中，命名为df
# df包含以下列：weight_gain, digestible_energy, study_id, feed, breed, additive, body_condition
df <- read_excel("D:\\0000研一\\狄---\\1.xlsx")
# 查看数据结构
str(df)
summary(df)
# 构建贝叶斯岭回归模型
# 将研究间异质性（No.）作为分组效应（随机效应）
## 构建贝叶斯岭回归模型
bri_model <- stan_glmer(
  DE ~ BW + (1 | No.),                              # 包含随机效应
  data = df,                                        # 数据集
  prior = hs(df = 1),                               # 稀疏马蹄先验，用于岭回归
  family = gaussian(),                              # 正态分布（线性回归）
  chains = 4,                                       # MCMC链数
  iter = 2000,                                      # 每条链的迭代次数
  seed = 123 ,                                      # 随机种子
  control = list(adapt_delta = 0.95)                # 增加 adapt_delta
)
# 模型结果
print(bri_model)
summary(bri_model)
# 查看summary结构
str(summary)
# 提取Rhat值
rhat_values <- summary(bri_model)[, "Rhat"]
print(rhat_values)
# 绘制轨迹图
# 加载 rstan 包
library(rstan)
# 使用 rstan 的 traceplot 函数
traceplot(bri_model$stanfit)
# 加载 bayesplot 包
library(bayesplot)
# 使用 bayesplot 绘制轨迹图
mcmc_trace(bri_model$stanfit)
# 获取有效样本大小（n_eff）
ess_values <- summary(bri_model)[, "n_eff"]
print(ess_values)    # 通常，如果ESS值小于100，可能需要更多的迭代次数
# 获取后验预测值
y_pred <- posterior_predict(bri_model)
# 绘制实际数据和后验预测值的对比
hist(y_pred, col = rgb(0, 0, 1, 0.5), main = "Posterior Predictive Check", xlab = "Predicted DE")
  hist(df$DE, col = rgb(1, 0, 0, 0.5), color="red",add = TRUE)
legend("topright", legend = c("Posterior Predictive", "Actual Data"), fill = c(rgb(0, 0, 1, 0.5), rgb(1, 0, 0, 0.5)))

# 计算残差（实际值与预测值的差异）
residuals <- df$DE - fitted(bri_model)
# 绘制残差图：残差与拟合值的关系
plot(fitted(bri_model), residuals, main = "Residuals vs Fitted", xlab = "Fitted values", ylab = "Residuals")
abline(h = 0, col = "red")
plot(fitted(bri_model), residuals,
     main = "Residuals vs Fitted", 
     xlab = "Fitted values", 
     ylab = "Residuals", 
     pch = 19,        # 设置点形状
     col = rgb(0.2, 0.4, 0.6, 0.6), # 使用半透明的蓝色
     cex = 0.8 )       # 调整点的大小
abline(h = 0, col = "red", lty = 2, lwd = 3)  # 添加 y = 0 的参考线

# 切分数据集为训练集和测试集（例如，80%训练集，20%测试集）
set.seed(123)
train_indices <- sample(1:nrow(df), size = 0.8 * nrow(df))
train_data <- df[train_indices, ]
test_data <- df[-train_indices, ]

# 在训练集上拟合模型
bri_model_train <- stan_glmer(DE ~ BW + (1 | No.), data = train_data, family = gaussian())
# 在测试集上进行预测
predictions <- posterior_predict(bri_model_train, newdata = test_data)
# 计算均方误差（MSE）和平均绝对误差（MAE）
mse <- mean((predictions - test_data$DE)^2)
mae <- mean(abs(predictions - test_data$DE))
print(paste("MSE: ", mse))
print(paste("MAE: ", mae))

## 计算WAIC
waic_results <- waic(bri_model)
print(waic_results)
# 计算DIC
dic_results <- dic.samples(bri_model, n.iter = 1000)
print(dic_results)
# 需要先加载 loo 包
library(loo)
# 使用 loo() 计算 LOO 交叉验证
loo_results <- loo(bri_model)
print(loo_results)
 
# 查看固定效应系数
coef(bri_model)
# 固定效应（自变量的系数）
fixef(bri_model)
# 随机效应（研究间的影响）
ranef(bri_model)
# 模型诊断图
plot(bri_model)
plot(bri_model) + 
  theme(axis.text.y = element_text(size = 10, hjust = 1),
        axis.text.x = element_text(size = 10, angle = 45, hjust = 1))
# 可视化结果
library(bayesplot)
posterior <- as.matrix(bri_model)
mcmc_intervals(posterior, pars = c("BW"))
library(bayesplot)
color_scheme_set("brightblue")
mcmc_intervals(
  posterior, 
  pars = c("BW"), 
  prob = 0.8, 
  prob_outer = 0.95
) +
  labs(
    title = "Posterior Distribution of Body Weight (BW)",
    x = "Estimate (Median and Interval)",
    y = "Parameter"
  ) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  theme_minimal() +
  theme(
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    plot.title = element_text(size = 14, face = "bold")
  )

# 检查所有参数的Rhat值是否接近1
print(bri_model, digits = 2, probs = c(0.025, 0.975))
library(bayesplot)
mcmc_areas(as.matrix(bri_model), pars = c("BW"))
# 检查残差是否服从正态分布
residuals <- residuals(bri_model)
# 设置布局为 1 行 2 列
par(mfrow = c(1, 2))  
hist(residuals)
qqnorm(residuals)
qqline(residuals)
# 创建直方图
p1 <- ggplot(data = data.frame(residuals), aes(x = residuals)) +
  geom_histogram(aes(y = ..density..), bins = 30, fill = "skyblue", color = "black") +
  geom_density(color = "red", size = 1) +
  labs(
    title = "Histogram of Residuals",
    x = "Residuals",
    y = "Density"
 ) +
 theme_minimal(base_size = 14) +
 theme(
   plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
  axis.title.x = element_text(size = 12),
  axis.title.y = element_text(size = 12)
 )
# 创建 Q-Q 图
p2 <- ggplot(data = data.frame(residuals), aes(sample = residuals)) +
  stat_qq(color = "blue", size = 1) +
  stat_qq_line(color = "red", size = 1) +
  labs(
    title = "Q-Q Plot of Residuals",
    x = "Theoretical Quantiles",
    y = "Sample Quantiles"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    axis.title.x = element_text(size = 12),
    axis.title.y = element_text(size = 12)
  )

##### 使用 gridExtra 排版两个图形#####
grid.arrange(p1, p2, ncol = 2)
## 模型的残差图和Q-Q图
par(mfrow = c(1, 2)) 
p3<- plot(fitted(bri_model), residuals,
          main = "Residuals vs Fitted", 
          xlab = "Fitted values", 
          ylab = "Residuals", 
          pch = 18,        # 设置点形状
          col = rgb(0.2, 0.4, 0.6, 0.6), # 使用半透明的蓝色
          cex = 1,        # 调整点的大小
          cex.axis = 1.4,  # 调整坐标轴标签的大小
          cex.lab = 1.4,   # 调整坐标轴标题的大小
          cex.main = 1.2,
          font =1)  # 调整主标题的大小
abline(h = 0, col = "red", lty = 2, lwd = 3)  # 添加 y = 0 的参考线

qqnorm((residuals),
  main = "Normal Q-Q Plot", 
  pch = 19, 
  col = rgb(0.2, 0.4, 0.6, 0.6), 
  cex = 1,         # 调整点的大小
  cex.axis = 1.6,  # 调整坐标轴标签的大小
  cex.lab = 1.4,   # 调整坐标轴标题的大小
  cex.main = 1.2,
  font = 1)  # 调整主标题的大小)
qqline((residuals), col = "red", lwd = 3)  # 调整 Q-Q 线的颜色和线宽



# 可视化固定效应的后验分布
# 提取后验样本
posterior_samples_rstanarm <- as.matrix(bri_model)  # 或者使用 as.data.frame(bri_model)
# 查看提取的后验样本
head(posterior_samples_rstanarm)
# 可视化后验分布
library(bayesplot)
mcmc_intervals(posterior_samples_rstanarm, pars = c("BW"))
df$predicted_MJ_gain <- fitted(bri_model)
head(df)
# 使用bayes_R2()计算R2
r2 <- bayes_R2(bri_model)
print(r2)
summary(r2)
r2_mean <- mean(r2)          # 均值
print(r2_mean)


#输入几个数验证一下
new_data <- data.frame(
  BW = c(27.5, 47.5, 75, 37.5, 62.5, 87.5, 110),  # 新的消化能值
  No. = factor(c(1, 1, 1, 1, 1, 1, 1)) )         # 新实验对应的研究编号
# 方法 1: 使用 predict() 获取点估计和置信区间
predicted_with_intervals <- posterior_predict(bri_model, newdata = new_data, allow_new_levels = TRUE)
posterior_samples <- posterior_predict(bri_model, newdata = new_data, allow_new_levels = TRUE)
# 计算后验均值和区间
posterior_means <- apply(posterior_samples, 2, mean)
posterior_median <- apply(posterior_samples, 2, median)
posterior_intervals <- apply(posterior_samples, 2, quantile, probs = c(0.025, 0.975))
# 输出结果
data.frame(Mean = posterior_means,posterior_median,
  Q2.5 = posterior_intervals[1, ],
  Q97.5 = posterior_intervals[2, ])



#体重和CP之间的关系
#体重和CP之间的关系
#体重和CP之间的关系
library(rstanarm)
# 假设数据存储在dataframe中，命名为df
# df包含以下列：weight_gain, digestible_energy, study_id, feed, breed, additive, body_condition
df <- read_excel("E:/0000研一/1.xlsx")
# 查看数据结构
str(df)
summary(df)
# 构建贝叶斯岭回归模型
# 将研究间异质性（No.）作为分组效应（随机效应）
## 构建贝叶斯岭回归模型
bri_model2 <- stan_glmer(
  CP ~ BW + (1 | No.),  # 包含随机效应
  data = df,                                        # 数据集
  prior = hs(df = 1),                               # 稀疏马蹄先验，用于岭回归
  family = gaussian(),                              # 正态分布（线性回归）
  chains = 4,                                       # MCMC链数
  iter = 2000,                                      # 每条链的迭代次数
  seed = 123 ,                                      # 随机种子
  control = list(adapt_delta = 0.95)                # 增加 adapt_delta
)
# 模型结果
print(bri_model2)
summary(bri_model2)
# 查看固定效应系数
coef(bri_model2)
# 固定效应（自变量的系数）
fixef(bri_model2)
# 随机效应（研究间的影响）
ranef(bri_model2)
# 模型诊断图
plot(bri_model2)
# 可视化结果
library(bayesplot)
posterior <- as.matrix(bri_model2)
mcmc_intervals(posterior, pars = c("BW"))
# rstanarm 模型
# 无效代码   summary(bri_model)$rhat
# 检查所有参数的Rhat值是否接近1
# 无效代码   summary(bri_model)$summary[, "Rhat"]
print(bri_model2, digits = 2, probs = c(0.025, 0.975))
library(bayesplot)
mcmc_areas(as.matrix(bri_model2), pars = c("BW"))
# 检查残差是否服从正态分布
residuals <- residuals(bri_model2)
hist(residuals)
qqnorm(residuals)
qqline(residuals)

## 模型的残差图和Q-Q图
par(mfrow = c(1, 2)) 
p6<- plot(fitted(bri_model2), residuals,
          main = "Residuals vs Fitted", 
          xlab = "Fitted values", 
          ylab = "Residuals", 
          pch = 18,        # 设置点形状
          col = rgb(0.2, 0.4, 0.6, 0.6), # 使用半透明的蓝色
          cex = 1,        # 调整点的大小
          cex.axis = 1.4,  # 调整坐标轴标签的大小
          cex.lab = 1.4,   # 调整坐标轴标题的大小
          cex.main = 1.2,
          font =1)  # 调整主标题的大小
abline(h = 0, col = "red", lty = 2, lwd = 3)  # 添加 y = 0 的参考线

qqnorm((residuals),
       main = "Normal Q-Q Plot", 
       pch = 19, 
       col = rgb(0.2, 0.4, 0.6, 0.6), # 使用半透明的蓝色
       cex = 1,        # 调整点的大小
       cex.axis = 1.4,  # 调整坐标轴标签的大小
       cex.lab = 1.4,   # 调整坐标轴标题的大小
       cex.main = 1.2,
       font =1)  # 调整主标题的大小)
qqline((residuals), col = "red", lwd = 2)  # 调整 Q-Q 线的颜色和线宽

## 计算WAIC
waic_results2 <- waic(bri_model2)
print(waic_results2)


# 可视化固定效应的后验分布
# 提取后验样本
posterior_samples_rstanarm <- as.matrix(bri_model2)  # 或者使用 as.data.frame(bri_model)
# 查看提取的后验样本
head(posterior_samples_rstanarm)
# 可视化后验分布
library(bayesplot)
mcmc_intervals(posterior_samples_rstanarm, pars = c("BW"))
df$predicted_CP_gain <- fitted(bri_model2)
head(df)
#输入几个数验证一下
new_data <- data.frame(
  BW = c(27.5, 47.5, 75, 37.5, 65, 100 ),  # 新的消化能值
  No. = factor(c(0, 0, 0, 0, 0, 0 )) )         # 新实验对应的研究编号
# 方法 1: 使用 predict() 获取点估计和置信区间
predicted_with_intervals <- posterior_predict(bri_model2, newdata = new_data, allow_new_levels = TRUE)
posterior_samples <- posterior_predict(bri_model2, newdata = new_data, allow_new_levels = TRUE)
# 计算后验均值和区间
posterior_means <- apply(posterior_samples, 2, mean)
posterior_median <- apply(posterior_samples, 2, median)
posterior_intervals <- apply(posterior_samples, 2, quantile, probs = c(0.025, 0.975))
# 输出结果
data.frame(Mean = posterior_means,posterior_median,
           Q2.5 = posterior_intervals[1, ],
           Q97.5 = posterior_intervals[2, ])




