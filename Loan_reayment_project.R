#Data Collection
loan_data=read.csv("C:/Users/hp/Desktop/excel datasets/loan_data1.csv")
str(loan_data)
loan_data=loan_data[-2]
loan_data=na.omit(loan_data);
#Here the target feature is not.fully.paid
table(loan_data$not.fully.paid)  
#Target feature is coded as factor
loan_data$not.fully.paid=factor(loan_data$not.fully.paid,levels = c("0","1"),  
                          labels = c("Fully_paid","Not_fully_paid"))  
round(prop.table(table(loan_data$not.fully.paid))*100,1)  
summary(loan_data[c("int.rate","installment","log.annual.inc")])#measurement scale should be approximately same 
#Normalizing features
normalise=function(x){  
  return((x-min(x))/(max(x)-min(x)))  
}  
loan_d=as.data.frame(lapply(loan_data[1:12],normalise)) 
summary(loan_d$revol.bal)  
sample_size=floor(0.75*nrow(loan_data));sample_size 
set.seed(123)
train_ind=sample(seq_len(nrow(loan_data)),size=sample_size);train_ind  
loan_train=loan_d[train_ind, ];loan_train   #Training Dataset  
loan_test=loan_d[-train_ind, ];loan_test    #Test Dataset  
loan_train_labels=loan_data[train_ind,13];loan_train_labels  
loan_test_labels=loan_data[-train_ind,13];loan_test_labels 
#Initialize a vector to store accuracy for each k
k_values <- 1:30  
k_nn=0; 
accuracy <- numeric(length(k_values))  
library(class) 
# Loop through each k value and perform k-NN  
for (k in k_values) {  
  pred <- knn(train = loan_train, test = loan_test, cl = loan_train_labels, k);                
  incorrect=sum(loan_test_labels!=pred)               
  mis_rate=sum(incorrect)/length(loan_test_labels)  
  k_nn[k]=mis_rate  
  cat(k,mis_rate,"\n")               
  accuracy[k] <- sum(pred == loan_test_labels) / length(pred)  
}  
#Choosing the k which has minimum misclassification rate 
k1=which.min(k_nn);k1  
# Plot of Accuracy v/s K  
 plot(k_values, accuracy, type = "b", col = "blue", pch = 19,                  
       xlab = "Number of Neighbors (k)", ylab = "Accuracy",                  
       main = "Choosing the Best k in k-NN")  
 #Training a Model on the Data  
library(class)  
loan_test_pred=knn(loan_train,loan_test,loan_train_labels,k=k1);loan_test_pred  
#Evaluating Model Performance  
library(gmodels)  
ct= CrossTable(loan_test_labels, loan_test_pred, prop.chisq = FALSE);ct  
Counts=ct$t;Counts
TP=Counts[1,1]; #True Positives  
TP
TN=Counts[2,2]; #True Negatives 
TN
FP=Counts[1,2]; #False Positives
FP
FN=Counts[2,1]; #Falae Negatives 
FN
