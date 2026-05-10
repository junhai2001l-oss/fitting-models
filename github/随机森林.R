# install.packages("ranger")
# install.packages("caret")
# install.packages("lattice")
rm(list=ls()) 
library(readxl)
# 加载数据
data <- read_excel("D:\\0000研一\\狄---\\随机森林（Random Forest）模型-MJ.xlsx")  # 替换为实际数据文件
# 分割训练集和测试集（70%训练集，30%测试集）
set.seed(123)  # 确保结果可重复
library(caret)
library(lattice)
train_index <- createDataPartition(data$DE, p = 0.7, list = FALSE)
train_data <- data[train_index, ]
test_data <- data[-train_index, ]
library(ranger)
# 构建随机森林模型
set.seed(123)
rf_model <- ranger(DE ~ ., data = train_data, num.trees = 500, mtry = 2, importance = "permutation")
# 查看特征重要性
rf_model$variable.importance
# 在测试集上预测
predictions <- predict(rf_model, test_data)      
# 如果使用 ranger 包
pred_values <- predictions$predictions
# 计算均方误差（MSE）
mse <- mean((test_data$DE - pred_values)^2)
cat("Mean Squared Error (MSE):", mse, "\n")
# 计算决定系数（R2）
r_squared <- 1 - sum((test_data$DE - pred_values)^2) / sum((test_data$DE - mean(test_data$DE))^2)
cat("R-squared:", r_squared, "\n")
# 实际值与预测值的关系图
plot(test_data$DE, pred_values, xlab = "Actual DE", ylab = "Predicted DE", main = "Actual vs Predicted")
abline(0, 1, col = "red")
# 基础 R 图形优化
par(mfrow = c(1, 2)) 
plot(test_data$DE, pred_values, 
     xlab = "Actual DE", 
     ylab = "Predicted DE", 
     main = "Actual vs Predicted", 
     pch = 19,                 # 设置点的形状（实心圆点）
     col = rgb(0.2, 0.6, 0.8, 0.6), # 设置点的颜色和透明度
     cex = 1,                # 设置点的大小
     bty = "l",                # 设置边框样式（'l'表示左边和底边框）
     xlim = c(min(test_data$DE, pred_values) - 1, max(test_data$DE, pred_values) + 1),  # 设置x轴范围
     ylim = c(min(test_data$DE, pred_values) - 1, max(test_data$DE, pred_values) + 1),  # 设置y轴范围
     las = 1,                  # 设置坐标轴刻度标签方向
     cex.axis = 1.2,           # 设置坐标轴刻度标签的字体大小
     cex.lab = 1.3)            # 设置坐标轴标签的字体大小

# 添加参考线
abline(0, 1, col = "red", lwd = 2)   # 增加参考线，lwd 设置线宽

# 计算模型的残差
residuals <- rf_model$predictions - train_data$DE

# 绘制残差直方图
library(ggplot2)
ggplot(data = data.frame(residuals), aes(x = residuals)) + 
  geom_histogram(binwidth = 0.5, color = "black", fill = "skyblue", alpha = 0.7) +
  labs(title = "Residuals Histogram", x = "Residuals", y = "Frequency") +
  theme_minimal() +
  geom_vline(aes(xintercept = 0), color = "red", linetype = "dashed")

# 设置布局为 1 行 2 列
par(mfrow = c(1, 2))  
# 改进残差分布图
# 绘制残差图
plot(residuals, 
     type = "p", 
     pch = 18,               # 设置点的形状为实心圆
     col = rgb(0.2, 0.6, 0.8, 0.6), # 设置点的颜色
     xlab = "Index",         # x轴标签
     ylab = "Residuals",     # y轴标签
     main = "Residuals for RFR Model",  # 标题
     cex = 1,        # 调整点的大小
     cex.axis = 1.4,  # 调整坐标轴标签的大小
     cex.lab = 1.4,   # 调整坐标轴标题的大小
     cex.main = 1.2,
     font =1)  # 调整主标题的大小
# 添加红色的参考线
abline(h = 0, col = "red", lwd = 2)  # 红色的横线
# 基本 Q-Q 图
qqnorm((residuals),
       main = "Normal Q-Q Plot", 
       pch = 19, 
       col = rgb(0.2, 0.6, 0.8, 0.6), 
       cex = 1,         # 调整点的大小
       cex.axis = 1.6,  # 调整坐标轴标签的大小
       cex.lab = 1.4,   # 调整坐标轴标题的大小
       cex.main = 1.2,
       font = 1)  # 调整主标题的大小)
qqline((residuals), col = "red", lwd = 3)  # 调整 Q-Q 线的颜色和线宽

#验证
# 创建一个新的输入数据框，用于模拟
input_data <- data.frame(
  BW = seq(20 , 50 , by = 2),  # 假设 DEI 在 5 到 10 之间变化
  "No." = "0",            # 固定品种为 BreedA
  stringsAsFactors = FALSE  # 避免将字符串自动转换为因子
)


# 查看输入数据框
print(input_data)
# 使用随机森林模型预测 DE
predicted_DE <- predict(rf_model, data = input_data)$predictions
# 将预测值添加到输入数据框中
input_data$Predicted_DE <- predicted_DE
# 查看结果
print(input_data)
#验证
# 创建一个新的输入数据框，用于模拟
input_data <- data.frame(
  BW = c(27.5, 47.5, 75, 37.5, 62.5, 87.5, 110),  # 假设 DEI 在 5 到 10 之间变化
  "No." = "0",            # 固定品种为 BreedA
  stringsAsFactors = FALSE  # 避免将字符串自动转换为因子
)

# 查看输入数据框
print(input_data)
# 使用随机森林模型预测 MJ
predicted_DE <- predict(rf_model, data = input_data)$predictions
# 将预测值添加到输入数据框中
input_data$Predicted_DE <- predicted_DE
# 查看结果
print(input_data)

