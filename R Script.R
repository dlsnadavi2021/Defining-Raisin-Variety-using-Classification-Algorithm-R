install.packages('caTools')
install.packages('dplyr')
install.packages('ggplot2')
install.packages('class')
install.packages('caret')
install.packages('corrplot')

library(caTools)
library(dplyr)
library(ggplot2)
library(class)
library(caret)
library(corrplot)

installed.packages("readxl")
library(readxl)

Raisin_Dataset=read_excel("C:\\Users\\dlsna\\OneDrive\\Documents\\KDU\\2nd Yr 1st Sem\\Data Mining\\Assignment 1\\Assignment\\Finale\\DLS_Nadavi\\Raisin_Dataset.xlsx")
View(Raisin_Dataset)

names(Raisin_Dataset)

summary(Raisin_Dataset)

head(Raisin_Dataset)

tail(Raisin_Dataset)

str(Raisin_Dataset)

dim(Raisin_Dataset)

Standard_Data=scale(Raisin_Dataset[,1:7])
Raisin_Data=cbind(Standard_Data,Raisin_Dataset[8])
head(Raisin_Data)

anyNA(Raisin_Data)

corrplot(cor(Raisin_Data[,-8]))

set.seed(101)
Sample<-sample.split(Raisin_Data$Class, SplitRatio=0.70)

Training<-subset(Raisin_Data,Sample==TRUE)
dim(Training)
Test<-subset(Raisin_Data,Sample==FALSE)
dim(Test)

Predicted_type=knn(Training[1:8],Test[1:8],Training$Class,k=1)
Error<-mean(Predicted_type!=Test$Class)
confusionMatrix(Predicted_type,as.factor(Test$Class))

Predicted_type<-NULL
Error_Rate<-NULL

for (i in 1:8){
  Predicted_type<-knn(Training[1:8],Test[1:8],Training$Class, k=i)
  Error_Rate[i]<-mean(Predicted_type!=Test$Class)
}

knn_Error<-as.data.frame(cbind(k=1:8,Error_type=Error_Rate))
knn_Error

ggplot(knn_Error,aes(k,Error_type))+
  geom_point()+
  geom_line()+
  scale_x_continuous(breaks=1:8)+
  theme_bw()+
  xlab("Value of K")+
  ylab('Error')

Predicted_type<-knn(Training[1:8],Test[1:8],Training$Class, k=2)
Error<-mean(Predicted_type!=Test$Class)
Error

confusionMatrix(Predicted_type,as.factor(Test$Class))

