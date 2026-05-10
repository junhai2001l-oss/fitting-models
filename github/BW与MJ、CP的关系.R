# 加载必要的包
# install.packages(c("lme4", "lmerTest", "ggplot2","lattice"))
# install.packages("readxl")# 如果尚未安装
# install.packages("performance")
rm(list=ls())     #清空环境
library(lme4)
library(lmerTest) # 提供混合效应模型的显著性检验
library(ggplot2)
library(readxl)
library(performance)
library(ggplot2)
library(scales) # 用于更好的格式控制
data <- read_excel("D:\\0000研一\\狄---\\1.xlsx")
# 查看数据结构
str(data)
summary(data)
# 检查 No. 的数量
length(unique(data$No.)) # 应为 112
#通过散点图和拟合曲线观察 BW 和 DE 之间的非线性关系：
a <- ggplot(data, aes(x = BW, y = DE)) + # 初始化图形，指定x轴为BW，y轴为DE
  geom_point(aes(color = as.factor(No.)), alpha = 1) +  # 绘制散点图，颜色根据No.分组，No.值相同的来源于收集的同一个人的实验，透明度设置为0.6
  geom_smooth(method = "lm", formula = y ~ poly(x, 2), color = "blue", se = FALSE) + # 绘制二次多项式拟合曲线，颜色为蓝色，去除标准误差带
  labs(title = "DE vs. BW with Polynomial Trend", x = "BW(Kg)", y = "DE(MJ/d)") + # 添加图形标题和轴标签
  theme_minimal()+  # 设置简洁的主题
  theme(
    # 添加坐标轴框线
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
    axis.text = element_text(size = 16 ),  # 设置坐标轴数字的大小为12
    axis.title = element_text(size = 14) # 设置坐标轴标签的大小为14
  );a
ggsave("BW-DE初步关系-2.2.pdf",height = 6, width =12)

# 简单线性混合模型
model_lm <- lmer(DE ~ BW + (1 | No.), data = data)
summary(model_lm)
#可视化线性混合模型
library(ggplot2)
# 使用主题和颜色
b <- ggplot(data, aes(x = BW, y = DE)) + 
    geom_point(color = "black", size = 1.4, shape = 19) + # 改变点的颜色、大小和形状
    geom_smooth(method = "lm", se = FALSE, color = "blue", linetype = "dashed", size = 1.2) + # 改变线的颜色、线型和大小
    theme_minimal() + # 使用简洁的主题
    labs(title = "BW vs DE", x = "BW(Kg)", y = "DE(MJ/d)") + # 添加标题和坐标轴标签
    theme(
     plot.title = element_text(hjust = 0.5, size =14), # 调整标题样式
      axis.title = element_text(size = 12), # 调整坐标轴标签样式
      panel.grid.major = element_line(color = "grey85"), # 调整主网格线颜色
      panel.grid.minor = element_blank() # 移除次网格线
    )
b
ggsave("简单线性拟合关系.pdf",height = 8, width =8)  

plot(model_lm)
# 二次多项式混合效应模型
model_poly2 <- lmer(DE ~ poly(BW, 2) + (1 | No.), data = data)
summary(model_poly2)
# 三次多项式混合效应模型
model_poly3 <- lmer(DE ~ poly(BW, 3) + (1 | No.), data = data)
summary(model_poly3)
# 二次多项式随机斜率模型
model_poly2_rs <- lmer(DE ~ poly(BW, 2) + (poly(BW, 2) | No.), data = data)
summary(model_poly2_rs)
# 三次多项式随机斜率模型
model_poly3_rs <- lmer(DE ~ poly(BW, 3) + (poly(BW, 3) | No.), data = data)
summary(model_poly3_rs)
# 使用 AIC/BIC 比较模型  AIC 和 BIC 是模型优劣的常用标准，值越低代表模型越优。
AIC(model_lm, model_poly2, model_poly3, model_poly2_rs, model_poly3_rs)
BIC(model_lm, model_poly2, model_poly3, model_poly2_rs, model_poly3_rs)
# 比较二次和三次模型
anova(model_poly2, model_poly3, model_poly2_rs, model_poly3_rs)  
# 绘制残差分布2rs
par(mfrow = c(2, 2))
plot(resid(model_poly2_rs), main = "Residuals for Random Slope Model")
qqnorm(resid(model_poly2_rs))
qqline(resid(model_poly2_rs))
# 设置布局为 1 行 2 列
par(mfrow = c(1, 2),pin = c(2, 3.5))  
# 改进残差分布图
plot(resid(model_poly2_rs), 
  main = "Residuals for Random Slope Model", 
  xlab = "Index", 
  ylab = "Residuals", 
  pch = 18,        # 设置点形状
  col = rgb(0.2, 0.4, 0.6, 0.6), # 使用半透明的蓝色
  cex = 1,        # 调整点的大小
  cex.axis = 1.4,  # 调整坐标轴标签的大小
  cex.lab = 1.4,   # 调整坐标轴标题的大小
  cex.main = 1.2,
  font =1)  # 调整主标题的大小
abline(h = 0, col = "red", lty = 2, lwd = 3)  # 添加 y = 0 的参考线
# 改进 Q-Q 图
qqnorm(resid(model_poly2_rs), 
  main = "Normal Q-Q Plot", 
  pch = 18,        # 设置点形状
  col = rgb(0.2, 0.4, 0.6, 0.6), # 使用半透明的蓝色
  cex = 1,        # 调整点的大小
  cex.axis = 1.4,  # 调整坐标轴标签的大小
  cex.lab = 1.4,   # 调整坐标轴标题的大小
  cex.main = 1.2,
  font =1)  # 调整主标题的大小
qqline(resid(model_poly2_rs), col = "red", lwd = 2)  # 调整 Q-Q 线的颜色和线宽


# 计算边际和条件 R2
r2_results <- r2(model_poly2_rs)
print(r2_results)
r2_results <- r2(model_lm)
print(r2_results)
print(model_poly2_rs)
# 可视化固定效应预测曲线
# 获取模型预测值（固定效应）
data$pred_fixed <- predict(model_poly2_rs, re.form = NA)  # 仅基于固定效应（忽略随机截距和随机斜率的组间差异），生成预测值
data$pred_total <- predict(model_poly2_rs)               # 同时包含随机效应
# 绘图：观察数据、固定效应曲线和完整预测曲线
c <- ggplot(data, aes(x = BW, y = DE)) +
  geom_point(alpha = 0.4, color = "black") +            # 原始数据点
  geom_line(aes(y = pred_fixed), color = "#377EB8", size = 1) +   # 固定效应曲线
  geom_line(aes(y = pred_total), color = "#e95f5c", size = 0.44, linetype = "dashed") + # 总预测曲线
  labs(title = "LME Model", x = "BW(Kg)", y = "DE(MJ/d)") +
  theme_minimal()+
  theme(
    # 添加坐标轴框线
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
    axis.text = element_text(size = 22),  # 设置坐标轴数字的大小为12
    axis.title = element_text(size = 22)  # 设置坐标轴标签的大小为14
  )+
  scale_color_manual(name = "Prediction Type", values = c("#5cc3e8", "#e95f5c"),
                     labels = c("Fixed Effects", "Full Effects"));c

ggsave("拟合图1.pdf",height = 6, width =12)  

# 随机效应提取与分析
ranef_summary <- ranef(model_poly2_rs)
print(ranef_summary)
# 可视化随机效应
random_effects_df <- data.frame(No. = rownames(ranef_summary$No.),
                                RandomEffect = ranef_summary$No.[, 1])
ggplot(random_effects_df, aes(x = No., y = RandomEffect)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "Random Effects (No.)", x = "No.", y = "Random Effect") +
  theme_minimal()

# 可视化随机效应改善
# 将 No. 转换为因子变量，避免轴上过多标签
random_effects_df$No. <- as.factor(random_effects_df$No.)

# 绘图
ggplot(random_effects_df, aes(x = No., y = RandomEffect)) +
  geom_point(size = 2, color = "steelblue", alpha = 0.7) +  # 调整点大小和透明度
  geom_hline(yintercept = 0, linetype = "dashed", color = "red", size = 1) +  # 参考线
  labs(
    title = "Random Effects by Number",
    subtitle = "Dashed line indicates zero random effect",
    x = "Number (No.)",
    y = "Random Effect"
  ) +
  theme_classic(base_size = 14) +  # 更改主题，提高整体视觉效果
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),  # 旋转 x 轴标签，防止重叠
    plot.title = element_text(face = "bold", hjust = 0.5),  # 标题居中加粗
    plot.subtitle = element_text(hjust = 0.5),  # 副标题居中
    axis.text = element_text(color = "black"),  # 坐标轴标签颜色
    axis.title = element_text(face = "bold")  # 坐标轴标题加粗
  )
print(model_poly2_rs)
#展示每个随机效应参数的标准差：
library(ggplot2)
random_effects <- data.frame(Effect = c("(Intercept)", "poly(BW, 2)1", "poly(BW, 2)2", "Residual"),
                             Std.Dev = c(3.979, 44.155, 37.779, 1.593))
ggplot(random_effects, aes(x = Effect, y = Std.Dev, fill = Effect)) +
  geom_bar(stat = "identity", width = 0.6, show.legend = FALSE) +
  labs(title = "Random Effects: Standard Deviations", x = "Effect", y = "Std.Dev") +
  theme_minimal()
#固定效应的系数估计
fixed_effects <- data.frame(Effect = c("(Intercept)", "poly(BW, 2)1", "poly(BW, 2)2"),
                              Estimate = c(31.31,136.99, -22.38))
ggplot(fixed_effects, aes(x = Effect, y = Estimate, fill = Effect)) +
  geom_bar(stat = "identity", width = 0.6, show.legend = FALSE) +
  labs(title = "Fixed Effects: Estimates", x = "Effect", y = "Estimate") +
  theme_minimal()
#相关性矩阵热图
library(reshape2)
cor_matrix <- matrix(c(1, 0.41, -0.01, 0.41, 1, -0.32, -0.01, -0.32, 1), nrow = 3, byrow = TRUE)
rownames(cor_matrix) <- colnames(cor_matrix) <- c("(Intercept)", "poly(BW, 2)1", "poly(BW, 2)2")  # 定义相关性矩阵
cor_df <- melt(cor_matrix)     # 转换为数据框
# 绘制热图
ggplot(cor_df, aes(Var1, Var2, fill = value)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", midpoint = 0) +
  labs(title = "Correlation of Random Effects", x = "", y = "") +
  theme_minimal()
# 创建新数据框，包含 BW 的值
new_data <- read_excel("D:\\0000研一\\狄---\\验证.xlsx") 
# 使用固定效应进行预测
new_data$MJ_pred_fixed <- round(predict(model_poly2_rs, newdata = new_data, re.form = NA),3)
# 使用固定效应 + 随机效应进行预测
new_data$MJ_pred_total <- round(predict(model_poly2_rs, newdata = new_data), 3)
print(new_data, n = 8)


#请注意
#请注意
#请注意
#以下是 DP与BW之间的关系，MJ与BW关系的二项式已经完成！
data <- read_excel("E:/0000研一/1.xlsx")
# 查看数据结构
str(data)
summary(data)
# 检查 No. 的数量
length(unique(data$No.)) # 应为 112
#通过散点图和拟合曲线观察 BW 和 CP 之间的非线性关系：
a1 <- ggplot(data, aes(x = BW, y = CP)) +    # 初始化图形，指定x轴为BW，y轴为CP
  geom_point(aes(color = as.factor(No.)), alpha = 1) +  # 绘制散点图，颜色根据Experiment分组，透明度设置为0.6
  geom_smooth(method = "lm", formula = y ~ poly(x, 2), color = "blue", se = FALSE) + # 绘制二次多项式拟合曲线，颜色为蓝色，去除标准误差带
  labs(title = "CP vs. BW with Polynomial Trend", x = "BW(Kg)", y = "CP(g/d)") + # 添加图形标题和轴标签
  theme_minimal() +
  theme(
    axis.text = element_text(size = 16 ),  # 设置坐标轴数字的大小为12
    axis.title = element_text(size = 14) # 设置坐标轴标签的大小为14
  )# 设置简洁的主题
a1
ggsave("BW-CP初步关系.pdf",height = 5, width =10)

# 简单线性混合模型
model_lm <- lmer(CP ~ BW + (1 | No.), data = data)
summary(model_lm)
# 使用主题和颜色
b1 <- ggplot(data, aes(x = BW, y = CP)) + 
    geom_point(color = "black", size = 1.4, shape = 19) + # 改变点的颜色、大小和形状
    geom_smooth(method = "lm", se = FALSE, color = "blue", linetype = "dashed", size = 1.2) + # 改变线的颜色、线型和大小
    theme_minimal() + # 使用简洁的主题
    labs(title = "BW vs CP", x = "BW(Kg)", y = "CP(g/d)") + # 添加标题和坐标轴标签
    theme(
      plot.title = element_text(hjust = 0.5, size =14), # 调整标题样式
      axis.title = element_text(size = 12), # 调整坐标轴标签样式
      panel.grid.major = element_line(color = "grey85"), # 调整主网格线颜色
      panel.grid.minor = element_blank() # 移除次网格线
      
    )
b1
ggsave("简单线性拟合关系2.pdf",height = 8, width =8)

plot(model_lm)
library(lme4)
# 二次多项式混合效应模型
model_poly2 <- lmer(CP ~ poly(BW, 2) + (1 | No.), data = data)
summary(model_poly2)
# 三次多项式混合效应模型
model_poly3 <- lmer(CP ~ poly(BW, 3) + (1 | No.), data = data)
summary(model_poly3)
# 二次多项式随机斜率模型
model_poly2_rs <- lmer(CP ~ poly(BW, 2) + (poly(BW, 2) | No.), data = data)
summary(model_poly2_rs)
# 三次多项式随机斜率模型
model_poly3_rs <- lmer(CP ~ poly(BW, 3) + (poly(BW, 3) | No.), data = data)
summary(model_poly3_rs)
# 使用 AIC/BIC 比较模型  AIC 和 BIC 是模型优劣的常用标准，值越低代表模型越优。
AIC(model_lm, model_poly2, model_poly3, model_poly2_rs, model_poly3_rs)
BIC(model_lm, model_poly2, model_poly3, model_poly2_rs, model_poly3_rs)
# 比较二次和三次模型
anova(model_poly2, model_poly3, model_poly2_rs, model_poly3_rs)  
# 绘制残差分布2rs
par(mfrow = c(2, 2))
plot(resid(model_poly2_rs), main = "Residuals for Random Slope Model")
qqnorm(resid(model_poly2_rs))
qqline(resid(model_poly2_rs))
# 设置布局为 1 行 2 列
par(mfrow = c(1, 2))  
# 改进残差分布图
plot(resid(model_poly2_rs), 
     main = "Residuals for Random Slope Model", 
     xlab = "Index", 
     ylab = "Residuals", 
     pch = 18,        # 设置点形状
     col = rgb(0.2, 0.4, 0.6, 0.6), # 使用半透明的蓝色
     cex = 1,        # 调整点的大小
     cex.axis = 1.4,  # 调整坐标轴标签的大小
     cex.lab = 1.4,   # 调整坐标轴标题的大小
     cex.main = 1.2,
     font =1)  # 调整主标题的大小
abline(h = 0, col = "red", lty = 2, lwd = 3)  # 添加 y = 0 的参考线
# 改进 Q-Q 图
qqnorm(resid(model_poly2_rs), 
       main = "Normal Q-Q Plot", 
       pch = 18,        # 设置点形状
       col = rgb(0.2, 0.4, 0.6, 0.6), # 使用半透明的蓝色
       cex = 1,        # 调整点的大小
       cex.axis = 1.4,  # 调整坐标轴标签的大小
       cex.lab = 1.4,   # 调整坐标轴标题的大小
       cex.main = 1.2,
       font =1)  # 调整主标题的大小)
qqline(resid(model_poly2_rs), col = "red", lwd = 2)  # 调整 Q-Q 线的颜色和线宽
# 计算边际和条件 R2
r2_results <- r2(model_poly2_rs)
print(r2_results)
r2_results <- r2(model_lm)
print(r2_results)
print(model_poly2_rs)
# 可视化固定效应预测曲线
# 获取模型预测值（固定效应）
data$pred_fixed <- predict(model_poly2_rs, re.form = NA)  # 仅基于固定效应（忽略随机截距和随机斜率的组间差异），生成预测值
data$pred_total <- predict(model_poly2_rs)               # 同时包含随机效应
# 绘图：观察数据、固定效应曲线和完整预测曲线
c2 <- ggplot(data, aes(x = BW, y = CP)) +
  geom_point(alpha = 0.4, color = "black") +            # 原始数据点
  geom_line(aes(y = pred_fixed), color = "blue", size = 1) +   # 固定效应曲线
  geom_line(aes(y = pred_total), color = "red", size = 0.3, linetype = "dashed") + # 总预测曲线
  labs(title = "LME Model", x = "BW(Kg)", y = "CP(g/d)") +
  theme_minimal()+
  theme(
    axis.text = element_text(size = 22),  # 设置坐标轴数字的大小为12
    axis.title = element_text(size = 22)  # 设置坐标轴标签的大小为14
  )+
  scale_color_manual(name = "Prediction Type", values = c("blue", "red"),
                     labels = c("Fixed Effects", "Full Effects"))
c2
ggsave("拟合图2.pdf",height = 6, width =10) 

# 随机效应提取与分析
ranef_summary <- ranef(model_poly2_rs)
print(ranef_summary)
# 可视化随机效应
random_effects_df <- data.frame(No. = rownames(ranef_summary$No.),
                                RandomEffect = ranef_summary$No.[, 1])
ggplot(random_effects_df, aes(x = No., y = RandomEffect)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "Random Effects (No.)", x = "No.", y = "Random Effect") +
  theme_minimal()
print(model_poly2_rs)
# 可视化随机效应改善
# 将 No. 转换为因子变量，避免轴上过多标签
random_effects_df$No. <- as.factor(random_effects_df$No.)

# 绘图
ggplot(random_effects_df, aes(x = No., y = RandomEffect)) +
  geom_point(size = 2, color = "steelblue", alpha = 0.7) +  # 调整点大小和透明度
  geom_hline(yintercept = 0, linetype = "dashed", color = "red", size = 1) +  # 参考线
  labs(
    title = "Random Effects by Number",
    subtitle = "Dashed line indicates zero random effect",
    x = "Number (No.)",
    y = "Random Effect"
  ) +
  theme_classic(base_size = 14) +  # 更改主题，提高整体视觉效果
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),  # 旋转 x 轴标签，防止重叠
    plot.title = element_text(face = "bold", hjust = 0.5),  # 标题居中加粗
    plot.subtitle = element_text(hjust = 0.5),  # 副标题居中
    axis.text = element_text(color = "black"),  # 坐标轴标签颜色
    axis.title = element_text(face = "bold")  # 坐标轴标题加粗
  )
print(model_poly2_rs)

#展示每个随机效应参数的标准差：
library(ggplot2)
random_effects <- data.frame(Effect = c("(Intercept)", "poly(BW, 2)1", "poly(BW, 2)2", "Residual"),
                             Std.Dev = c(48.76, 364.29, 571.27, 28.26))
ggplot(random_effects, aes(x = Effect, y = Std.Dev, fill = Effect)) +
  geom_bar(stat = "identity", width = 0.6, show.legend = FALSE) +
  labs(title = "Random Effects: Standard Deviations", x = "Effect", y = "Std.Dev") +
  theme_minimal()
#固定效应的系数估计
fixed_effects <- data.frame(Effect = c("(Intercept)", "poly(BW, 2)1", "poly(BW, 2)2"),
                            Estimate = c(350.3,1078, -400.3))
ggplot(fixed_effects, aes(x = Effect, y = Estimate, fill = Effect)) +
  geom_bar(stat = "identity", width = 0.6, show.legend = FALSE) +
  labs(title = "Fixed Effects: Estimates", x = "Effect", y = "Estimate") +
  theme_minimal()
#相关性矩阵热图
library(reshape2)
cor_matrix <- matrix(c(1, 0.54, 0.20, 0.54, 1,-0.71, 0.20, -0.71, 1), nrow = 3, byrow = TRUE)
rownames(cor_matrix) <- colnames(cor_matrix) <- c("(Intercept)", "poly(BW, 2)1", "poly(BW, 2)2")  # 定义相关性矩阵
cor_df <- melt(cor_matrix)     # 转换为数据框
# 绘制热图
ggplot(cor_df, aes(Var1, Var2, fill = value)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", midpoint = 0) +
  labs(title = "Correlation of Random Effects", x = "", y = "") +
  theme_minimal()
# 创建新数据框，包含 BW 的值
new_data <- read_excel("E:/0000研一/验证.xlsx") 
# 使用固定效应进行预测
new_data$MJ_pred_fixed <- predict(model_poly2_rs, newdata = new_data, re.form = NA)
# 使用固定效应 + 随机效应进行预测
new_data$MJ_pred_total <- predict(model_poly2_rs, newdata = new_data)
print(new_data, n = 6)

