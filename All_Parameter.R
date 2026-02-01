setwd("G:/Paper_Writing/Paper/Gradient Booster/Scenario 01")
#Importing data
library(tidyverse)
Dataset=All_Parameter
str(Dataset)
view=(All_Parameter)
#set seed
set.seed(12345)
#Splitting Dataset
index = sample(3,nrow(Dataset),replace = TRUE,prob=c(0.7,0.15,.15))
tndata <- Dataset[index==1,]
tsdata <- Dataset[index==2,]
vdata <- Dataset[index==3,]
view=(tndata)
view=(tsdata)
view=(vdata)
head(vdata)
#Multiple linear regression model
results <- lm(Hardingebridge_Q ~ WL_1+WL_2+WL_3+WL_4+WL_5+WL_6+WL_7+WL_8+WL_9+WL_10+WL_11+WL_12+Precipitation+Precipitable_Water+Volumetric_Soil_Water,tndata)  
summary(results)
#gbm Model Preperation
library(e1071)
library(randomForest)
library(gbm)
gbm_results <- gbm(formula = Hardingebridge_Q ~ WL_1+WL_2+WL_3+WL_4+WL_5+WL_6+WL_7+WL_8+
                     WL_9+WL_10+WL_11+WL_12+Precipitation+
                     Precipitable_Water+Volumetric_Soil_Water,
                   data = tndata,
                   distribution = "gaussian",
                   n.trees = 500,
                   interaction.depth = 3,
                   shrinkage = 0.01,
                   n.minobsinnode = 5,
                   bag.fraction = 0.7,
                   verbose = FALSE)
summary(gbm_results)
print(gbm_results)
#Prediction using gbm of test data
ypred_gbm <- predict(gbm_results,newdata=tsdata)
tsdata$predictedQ <- ypred_gbm
n<-nrow(tsdata)
tsdata$seq <- seq(1,n,1)
write.csv(tsdata,"DATA_FOR_testing.csv",row.names = FALSE)
library(ggplot2)
library(ggpubr)
#gbm regression plot for test data
ggplot(tsdata,aes(x=Hardingebridge_Q,y=predictedQ))+
  geom_point(color='magenta',alpha = 0.6,size=1)+
  geom_smooth(se=0, method = 'lm',formula = y~x)+
  xlab(expression(Observed~Q~(m^3/s)))+ylab(expression(Predicted~Q~(m^3/s)))+
  ggtitle('Regression plot of testing dataset')+
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5))+
  theme(aspect.ratio = 1)+
  stat_regline_equation(label.x=20000, label.y=88000)+
  stat_cor(aes(label=..rr.label..), label.x=20000, label.y=75000)
  ggsave(path = "G:/Paper_Writing/Paper/Gradient Booster/Scenario 01", filename = "Regression_plot_of_testing_dataset of Scenario 01.jpeg")
#Prediction using gbm of validation data
  ypred_Validation_gbm <- predict(gbm_results,newdata=vdata)
  vdata$predictedQ <- ypred_Validation_gbm
  n<-nrow(vdata)
  vdata$seq <- seq(1,n,1)
  write.csv(vdata,"DATA_FOR_Validation.csv",row.names = FALSE)
#gbm regression plot for validation data  
  ggplot(vdata,aes(x=Hardingebridge_Q,y=predictedQ))+
    geom_point(color='magenta',alpha = 0.6,size=1)+
    geom_smooth(se=0, method = 'lm',formula = y~x)+
    xlab(expression(Observed~Q~(m^3/s)))+ylab(expression(Predicted~Q~(m^3/s)))+
    ggtitle('Regression plot of validation dataset')+
    theme_bw() +
    theme(plot.title = element_text(hjust = 0.5))+
    theme(aspect.ratio = 1)+
    stat_regline_equation(label.x=20000,label.y=88000)+
    stat_cor(aes(label=..rr.label..), label.x=20000, label.y=75000)
  ggsave(path = "G:/Paper_Writing/Paper/Gradient Booster/Scenario 01", filename = "Regression plot of Validation dataset of Scenario 01.jpeg")
  # prediction using gbm of Training dataset
  ypred_All_gbm <- predict(gbm_results,newdata=tndata)
  tndata$predictedQ <- ypred_All_gbm
  n<-nrow(tndata)
  tndata$seq <- seq(1,n,1)
  write.csv(tndata,"Data_For_Training.csv",row.names = FALSE)
  #gbm regression plot for training data  
  ggplot(tndata,aes(x=Hardingebridge_Q,y=predictedQ))+
    geom_point(color='magenta',alpha = 0.6,size=1)+
    geom_smooth(se=0, method = 'lm',formula = y~x)+
    xlab(expression(Observed~Q~(m^3/s)))+ylab(expression(Predicted~Q~(m^3/s)))+
    ggtitle('Regression plot of Training dataset')+
    theme_bw() +
    theme(plot.title = element_text(hjust = 0.5))+
    theme(aspect.ratio = 1)+
    stat_regline_equation(label.x=20000, label.y=88000)+
    stat_cor(aes(label=..rr.label..), label.x=20000, label.y=75000)
  ggsave(path = "G:/Paper_Writing/Paper/Gradient Booster/Scenario 01", filename = "Regression plot of training dataset of Scenario 01.jpeg")
  #Prediction using gbm of All dataset
  ypred_All_gbm <- predict(gbm_results,newdata=Dataset)
  Dataset$predictedQ <- ypred_All_gbm
  n<-nrow(Dataset)
  Dataset$seq <- seq(1,n,1)
  write.csv(Dataset,"Total_Validated_Data.csv",row.names = FALSE)
  #gbm regression plot for all data  
  ggplot(Dataset,aes(x=Hardingebridge_Q,y=predictedQ))+
    geom_point(color='magenta',alpha = 0.6,size=1)+
    geom_smooth(se=0, method = 'lm',formula = y~x)+
    xlab(expression(Observed~Q~(m^3/s)))+ylab(expression(Predicted~Q~(m^3/s)))+
    ggtitle('Regression plot of All dataset')+
    theme_bw() +
    theme(plot.title = element_text(hjust = 0.5))+
    theme(aspect.ratio = 1)+
    stat_regline_equation(label.x=20000, label.y=88000)+
    stat_cor(aes(label=..rr.label..), label.x=20000, label.y=75000)
  ggsave(path = "G:/Paper_Writing/Paper/Gradient Booster/Scenario 01", filename = "Regression plot of all dataset of Scenario 01.jpeg")
  # Time series plot
  library(reshape2)
  library(scales)
  df1 <-Dataset
  colnames(df1) <- c('Date','WL_1','WL_2','WL_3','WL_4','WL_5','WL_6','WL_7','WL_8','WL_9','WL_10','WL_11','WL_12','Precipitation','Precipitable Water','Volumetric Soil Water','Observed Q','Year','Predicted Q','Seq')
  head(df1)
  df2 <- df1 %>%
    select(Year, `Observed Q`, `Predicted Q`) %>%
    gather(key = "Legend", value = "Discharge", -Year)
  df2$Year <- as.Date(as.character(df2$Year),'%d/%m/%Y')
  ggplot(df2, aes(x = Year, y = Discharge)) + 
    xlab(expression(Year))+ylab(expression(Discharge~(m^3/s)))+
    geom_line(aes(linetype = Legend,color=Legend), size = 0.5) +
     scale_linetype_manual(values=c("solid", "dashed"))+
    scale_x_date(labels = date_format("%m-%Y"), date_breaks = "06 months") +
    scale_y_continuous(breaks = seq(0,60000,by=10000))+
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5,size=8)) +
    ggtitle('Time Series Plot of Discharge at Hardinge Bridge station for Model Scenario A-01')+
    theme(plot.title = element_text(hjust = 0.5,size=10))+
    scale_color_manual(values = c("blue","coral2"))+
    theme(legend.position=c(0.14,0.87))+
    theme(legend.text = element_text(size=6),legend.title = element_text(size=8))+
    theme(panel.background = element_rect(fill='transparent'))+
    theme(panel.border = element_rect(fill = "transparent",color = "Black",size = 0.5))+
    theme(legend.background = element_rect(colour = 'black', fill = 'white', linetype='solid',size = 0.25))
  ggsave(path = "G:/Paper_Writing/Paper/Gradient Booster/Scenario 01", filename = "Time series plot of Q_Scenario_01.jpeg",dpi=600)
  #Goodness of fit(GOF) computation
  library(zoo)
  library(hydroGOF)
  Observed <- as.numeric(df1$`Observed Q`)
  Predicted <- as.numeric(df1$`Predicted Q`)
  gof(sim = Predicted, obs = Observed)
  write.csv(gof(sim = Predicted, obs = Observed),"GOF for Scenario 01.csv")
  #rm(list = ls())