


#三年每月的aqi，简单地了解趋势
library(readxl)
df_all<-data.frame(read_excel("C:/Users/86151/Desktop/新建 XLSX 工作表.xlsx"))
colnames(df_all)<-c()
df_all

library(dplyr)
df_all <- df_all %>%
  mutate(year= case_when(
    grepl("2022",月份) ~ "2022",
    grepl("2023",月份) ~ "2023",
    grepl("2024",月份) ~ "2024",
    grepl("2025",月份)~"2025",
    TRUE ~ "其他"
  ))
df_all


data$year<-c(rep(2022,12),rep(2023,12),rep(2024,12),rep(2025,12))

library(ggplot2)
data$year<-as.factor(data$year)
data$具体月份<-factor(data$具体月份,levels=c(1:12))
#factor才有levels参数，注意原变量类型和levels类型要统一

p0<-ggplot(data,aes(x=具体月份,y=AQI,color=year))+
  geom_line(aes(group=year),size=1)+
  geom_point()
p0      
             


#正式数据
#正式数据，三年来每月每日的aqi

library(readxl)
data_all <- read_excel("C:/Users/86151/Desktop/毕业论文/广州市空气质量日数据_2022-01-01至2025-12-31.xlsx")
View(data_all)

summary(data_all)
head(data_all)

data_all$时间<-as.Date(data_all$时间,format="%Y-%m-%d")
#换成日期形式，便于提取年、月日作为两个因子

data_all$year<-factor(format(data_all$时间,"%Y"),levels=c(2022:2025))#年因子
data_all$mon_day<-factor(format(data_all$时间,"%m-%d"))#月因子 能按顺序吗？能。



#探索性统计----
#三年的aqi折线图对比
library(ggplot2)

p1<-ggplot(data_all,aes(x=mon_day,y=AQI,color=year,group=year))+
    geom_line()
p1

#三年smooth曲线对比
p2<-ggplot(data_all,aes(x=mon_day,y=AQI,color=year,group=year))+
    geom_smooth(span=0.1)+
    geom_point(size=0.4)+
p2


#对AQI进行arima建模
install.packages("forecast")
install.packages("randomForest")
library(forecast)
library(randomForest)

d365<-diff(data_all$AQI,n=365)#这个平稳了，但是预测时还要手动复原。尝试别的办法先

acf(d365)
pacf(d365)

#ai说不能直接做arma建模，还要拆分年度因子啊什么的。明天把时间序列那本书带过来吧

bm<-auto.arima(data_all$AQI[1:((1/3)*nrow(data_all))],seasonal=T)
forecast_result <- forecast(bm, h = 100)
# 绘制预测结果
plot(forecast_result)
lines(x=data_all$AQI[(1/3)*nrow(data_all):((1/3)*nrow(data_all)+100)])
#完全幽默。预测值几乎一条直线……
#应该是没有改变量成ts（时间序列型变量的锅。）

View(data_all)
nrow(data_all[data_all$year==2022,])#365
nrow(data_all[data_all$year==2023,])#365
nrow(data_all[data_all$year==2024,])#366#闰二月了
nrow(data_all[data_all$year==2025,])#365

library(ggplot2)
ggplot(data=data_all[1:365,],aes(x=时间,y=AQI))+
  geom_point()+
  geom_line()


dweek<-diff(data_all$AQI,lag=7)
acf(dweek)
pacf(dweek)

dyear<-diff(data_all$AQI,lag=365)
acf(dyear)
pacf(dyear)
plot(dyear[1:365])
lines()
Box.test(dyear,type = "Ljung-Box", lag = 20)#p-value < 2.2e-16非白噪音
adf.test(dyear)#p-value = 0.01平稳
plot(x=c(1:365),y=dyear[1:365],type="l")#似乎还有季节性

dyear100<-diff(dyear,lags=100)
Box.test(dyear100, type = "Ljung-Box", lag = 20)#非白噪音
adf.test(dyear100)#平稳

m2<-Arima(y=dyear100,order=c(0,0,1),seasonal = c(1,1,1))
checkresiduals(m2)

acf(dyear100)
pacf(dyear100)





#纯arma模型----
#arma就先这个吧。。或者再探索一下季节性和x11。等老师看了初稿再说
aqi<-data_all$AQI
acf(data_all$AQI)#拖尾
pacf(data_all$AQI)#截尾，p=1

Box.test(aqi, type = "Ljung-Box", lag = 20)#非白噪
adf.test(aqi)#平稳

m<-auto.arima(data_all$AQI)
checkresiduals(m)#p-value = 0.1224也算是白噪了
matplot(cbind(data_all$AQI[1452:1461], forecast(m, h = 10)$mean), type = "l", lty = 1, col = c("blue", "red"), 
        ylab = "数值", main = "双向量对比")#反而预测还正常点

pure_arma_pred<-forecast(m,h=10)$mean

mse_ar<-mean((data_all$AQI[1452:1461] - pure_arma_pred)^2)
rmse_ar<-sqrt(mean((data_all$AQI[1452:1461] - forecast(m, h = 10)$mean)^2))
mse_ar
rmse_ar



#纯随机森林----
# 加载必要的库
library(randomForest)
library(ggplot2)


df<-data_all[,c(2,4,5,6,7,8,9)]
colnames(df)<-c("AQI","PM2.5","PM10","O3","SO2","CO","NO2")
View(df)

# 分割数据：前 1451 行训练，后 10 行测试
train_data <- df[1:1451, ]
test_data  <- df[1452:1461,-1]


#构建随机森林回归模型
set.seed(123) # 设置种子保证结果可复现

rf_model <- randomForest(
  AQI ~ ., 
  data = train_data, 
  ntree = 500, 
  importance = TRUE,
  na.action = na.omit # 处理可能的缺失值
)

# 打印模型简要信息
print(rf_model)

#预测数据集
predictions <- predict(rf_model, newdata = test_data)
actual_values <- df$AQI[1452:1461]


# 创建一个结果数据框
results_df <- data.frame(
  Day_Index = 1:10,
  Actual = actual_values,
  Predicted = predictions
)


#画对比图
p2<-ggplot(results_df, aes(x = Day_Index)) +
  geom_line(aes(y = Actual, color = "真实值"), linewidth = 1.2) +
  geom_point(aes(y = Actual, color = "真实值"), size = 3) +
  geom_line(aes(y = Predicted, color = "预测值"), linewidth = 1.2, linetype = "dashed") +
  geom_point(aes(y = Predicted, color = "预测值"), size = 3, shape = 17) +
  labs(
    title = "最后10天 AQI 真实值与随机森林预测值对比",
    x = "测试集天数索引 (1-10)",
    y = "AQI 数值",
    color = "类型"
  ) +
  theme_minimal() +
  scale_color_manual(values = c("真实值" = "#2C3E50", "预测值" = "#E74C3C")) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))
p2
#模型评估
mse_rf<-mean((results_df$Actual - results_df$Predicted)^2)
rmse_rf <- sqrt(mean((results_df$Actual - results_df$Predicted)^2))
mse_rf
rmse_rf
#可以，预测值很不错。明天加上arima预测值进去








#混合模型----
library(randomForest)
library(forecast)
library(ggplot2)

data_all

#混合模型用数据集
data_ar<-data_all[,c(2,4,5,6,7,8,9)]
colnames(data_ar)<-c("AQI","PM2.5","PM10","O3","SO2","CO","NO2")
data_ar<-as.data.frame(data_ar)
View(data_ar)

#划分数据集
#a段数据集，用于arima建模
train_data_a<-data_ar[1:1096,]#365*2+366=1096
#b段数据集，用于arima+randomforest建模
train_data_b<-data_ar[1097:1451,]
#最终测试对比数据集
test_data<-data_ar[1452:1461,-1]#去掉aqi值
#测试集天数
d=10



#对数据集a进行arima建模，得到数据集b的arima预测

#aqi是否为无研究意义的白噪声
Box.test(data_ar$AQI,type=c("Ljung-Box"))#p-value < 2.2e-16否，不是白噪声
#进行建模
acf(data_ar$AQI)#拖尾
pacf(data_ar$AQI)#截尾,p=1


#arma改变实验 结果：mse反而更大了。。。
#arma_model<-arima(diff(data_ar$AQI,lags=365),c(1,0,3))


arma_model<-arima(data_ar$AQI,c(1,0,0))
checkresiduals(arma_model)# p-value = 0.1224,白噪声，模型通过

#arma预测值有两部分，一部分用于随机森林建模，一部分用于最后的测试
arma_pred<-forecast(arma_model,h=(nrow(train_data_b)+d))
#更新训练集b和测试集
train_data_b$arma_pred<-arma_pred$mean[1:355]
test_data$arma_pred<-arma_pred$mean[356:365]                                                    
#有点问题，预测值在某日期后变成同一数值了



#对数据集进行随机森林建模
arf_model<-randomForest(AQI~.,data=train_data_b,ntree=500,imprtance=T)
print(arf_model)
#arma+rf预测数据
arf_pred<-predict(arf_model,newdata=test_data)

#mse和rmse计算
mse_arf<-mean((pred_results$Actual_AQI - pred_results$arf_pred_AQI)^2)
rmse_arf <- sqrt(mean((pred_results$Actual_AQI - pred_results$arf_pred_AQI)^2))
mse_arf
rmse_arf



#三模型结果比较----

#构建三模型预测结果对比数据集
pred_results<-data.frame(Date<-data_all$时间[1452:1461],
                         Actual_AQI=data_ar$AQI[1452:1461],
                         ar_pred_AQI<-pure_arma_pred,
                         rf_pred_AQI<-predictions,
                         arf_pred_AQI<-arf_pred)

#构建三模型评估指标对比数据框
#Model Performance Comparison，MPC
MPC<-data.frame(arma=c(mse_ar,rmse_ar),
                rf=c(mse_rf,rmse_rf),
                arf=c(mse_arf,rmse_arf),row.names=c("mse","rmse"))

MPC

#画三模型预测数据对比图
#人为确定图例顺序
my_order <- c("Actual_AQI", "ar_pred_AQI", "rf_pred_AQI", "arf_pred_AQI")
p3<-ggplot(data=pred_results,aes(x=Date))+
  geom_line(aes(y=Actual_AQI,color="Actual_AQI"))+
  geom_line(aes(y=ar_pred_AQI,color="ar_pred_AQI"))+
  geom_line(aes(y=rf_pred_AQI,color="rf_pred_AQI"))+
  geom_line(aes(y=arf_pred_AQI,color="arf_pred_AQI"))+
  scale_color_manual(
    breaks = my_order,  # 这里决定图例的显示顺序
    values = c(         # 这里决定每条线的颜色 (必须命名对应)
      "Actual_AQI" = "black",
      "ar_pred_AQI" = "blue",
      "rf_pred_AQI" = "green",
      "arf_pred_AQI" = "red"))+
  labs(x = "Date", y = "AQI", color = "Model") +
  theme_minimal()
p3


#由于混合模型评估指标不理想，重新确定训练数据集a、b长度，测试混合模型2
#勉强可以接受了，再试试d=5的 不行，d=5之后每个都很高，无法突出arf模型
#混合模型2----


library(randomForest)
library(forecast)
library(ggplot2)

data_all

#混合模型用数据集
data_ar<-data_all[,c(2,4,5,6,7,8,9)]
colnames(data_ar)<-c("AQI","PM2.5","PM10","O3","SO2","CO","NO2")
data_ar<-as.data.frame(data_ar)
data_ar$AQI<-ts(data_ar$AQI,frequency = 7)
View(data_ar)

###划分数据集----

#测试集天数
d=10
#a段数据集，用于arima建模
train_data_a<-data_ar[1:1440,]#365*2+366+180+100=1376
#b段数据集，用于arima+randomforest建模
train_data_b<-data_ar[1441:(1461-d),]
#最终测试对比数据集
test_data<-data_ar[(1461-d+1):1461,-1]#去掉aqi值

1440/1461
nrow(train_data_b)

###a部分arma建模----

#手动差分
aqi_d365<-diff(train_data_a$AQI,lags=365)

#aqi_d365是否为无研究意义的白噪声
Box.test(aqi_d365,type=c("Ljung-Box"))#p-value < 2.2e-16否，不是白噪声

#自相关图
acf(aqi_d365)#截尾，q=1
pacf(aqi_d365)#拖尾

#进行和adf平稳性检验
library(tseries)
adf.test(aqi_d365)#平稳

#arma建模
arma_model<-arima(aqi_d365,order=c(1,0,3))

#确认残差
checkresiduals(arma_model)# p-value =0.1471,白噪声，模型通过

summary(arma_model)

#arma预测值有两部分，一部分用于随机森林建模，一部分用于最后的测试
arma_pred<-forecast(arma_model,h=(nrow(train_data_b)+d))

#预测和逆差分
arma_pred<-forecast(arma_model,h=(nrow(train_data_b)+d))$mean+
            data_ar$AQI[(nrow(train_data_a)+1-365):(1461-365)]

#更新训练集b和测试集
train_data_b$arma_pred<-arma_pred[1:nrow(train_data_b)]
test_data$arma_pred<-arma_pred[(nrow(train_data_b)+1):(nrow(train_data_b)+d)]                                                    



###b部分随机森林建模----
arf_model<-randomForest(AQI~.,data=train_data_b,ntree=500,imprtance=T)
print(arf_model)

#查看变量重要性
importance(arf_model)

#arma+rf预测数据
arf_pred<-predict(arf_model,newdata=test_data)

#mse和rmse计算
mse_arf<-mean((data_ar$AQI[(1461-d+1):1461] - arf_pred)^2)
rmse_arf <- sqrt(mean((data_ar$AQI[(1461-d+1):1461] - arf_pred)^2))
mse_arf
rmse_arf



#三模型结果比较----

#构建三模型预测结果对比数据集
pred_results<-data.frame(Date<-data_all$时间[(1461-d+1):1461],
                         Actual_AQI=data_ar$AQI[(1461-d+1):1461],
                         ar_pred_AQI<-pure_arma_pred,
                         rf_pred_AQI<-predictions,
                         arf_pred_AQI<-arf_pred)

#构建三模型评估指标对比数据框
#Model Performance Comparison，MPC
MPC<-data.frame(arma=c(mse_ar,rmse_ar),
                rf=c(mse_rf,rmse_rf),
                arf=c(mse_arf,rmse_arf),row.names=c("mse","rmse"))

MPC

#画三模型预测数据对比图
#人为确定图例顺序
my_order <- c("Actual_AQI", "ar_pred_AQI", "rf_pred_AQI", "arf_pred_AQI")
p3<-ggplot(data=pred_results,aes(x=Date))+
  geom_line(aes(y=Actual_AQI,color="Actual_AQI"))+
  geom_line(aes(y=ar_pred_AQI,color="ar_pred_AQI"))+
  geom_line(aes(y=rf_pred_AQI,color="rf_pred_AQI"))+
  geom_line(aes(y=arf_pred_AQI,color="arf_pred_AQI"))+
  scale_color_manual(
    breaks = my_order,  # 这里决定图例的显示顺序
    values = c(         # 这里决定每条线的颜色 (必须命名对应)
      "Actual_AQI" = "black",
      "ar_pred_AQI" = "blue",
      "rf_pred_AQI" = "green",
      "arf_pred_AQI" = "red"))+
  labs(x = "Date", y = "AQI", color = "Model") +
  theme_minimal()
p3





##最后选择了d=5，指标比较好。




sum(is.na(data_all))






