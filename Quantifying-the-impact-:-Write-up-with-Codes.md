``![Decison Tree](C:\Users\Ritesh Kumar\R\Decision Tree.png)
# Objective: With the help of the link mentioned below and data set made available by the authors on the study of the Wearable computing (wearable censors) tom measure the impact of how well a particular physical activity is execution.
The focus had always been on the quantum of the various exercise done but not on the manner in which they are executed.

#References:
1."http://groupware.les.inf.puc-rio.br/har#literature"
2.Ugulino, W.; Cardador, D.; Vega, K.; Velloso, E.; Milidiu, R.; Fuks, H. Wearable Computing: Accelerometers' Data Classification of Body Postures and Movements

# Code:
# Step1: Importing the data pml_testing and pml_trianing from the links provided 

getwd()#"C:/Users/Ritesh Kumar/R"
Main_Data_Train<-read.csv("C://Users//Ritesh Kumar//R//pml-training.csv",na.strings=c("NA","#DIV/0!",""))

#20 Observations with 160 variables

Main_Data_Test<-read.csv("C://Users//Ritesh Kumar//R//pml-testing.csv",na.strings=c("NA","#DIV/0!",""))
#19622 observations with 160 variables
#Step2:Summarizing the information
# Dependent Variable Used : classe; classe 

summary(Main_Data_Train$classe)
#  A    B    C    D    E 
#5580 3797 3422 3216 3607 
library(caret)
set.seed(3388)

#Step3:Data Partitioning

inTrain <- createDataPartition(Main_Data_Train$classe, p=0.7, list=FALSE)
myTraining <- Main_Data_Train[inTrain, ]
myTesting <- Main_Data_Train[-inTrain, ]
dim(myTraining); #[1] 13737   160
dim(myTesting)#[1] 5885  160
head(myTraining)# NA in a large no of coloumns 

#Step4:Data Cleaning and Feature Engineering:
#Remove the first coloumn as it is a serial No 
# A number of packages like mlBench and Boruta tried for Feature Engineering
# List wise deletion of missing values ;Should not be doing list wise deletion as at least one column contains "NA" and
hence it results in zero no of rows.

myTraining1 <- myTraining[complete.cases(myTraining),]
myTraining1<-myTraining[ , ! apply( myTraining , 2 , function(x) any(is.na(x)) ) ]
dim(myTraining1)
# the bove code results in 60 variables , all columns with only NA s removed

install.packages("mlbench")
library(mlbench)
install.packages("doMC")
control<-trainControl(method="repeatedcv", number=10,repeats=3)
model<-train(classe~.,data=myTraining1, method="lvq",preprocess="scale",trainCOntrol=control)
importance <- varImp(model, scale=FALSE)
print(importance)

# Removing variables with no importance 
This is achieved by removing nearly zero variance variable as they will not show up any discriminatory power.
Also remove variables with large no of "NA s" , say more than or equal to 70%
nzv <- nearZeroVar(myTraining1, saveMetrics=TRUE)
myTraining1 <- myTraining1[,nzv$nzv==FALSE]

nzv<- nearZeroVar(myTesting,saveMetrics=TRUE)
myTesting <- myTesting[,nzv$nzv==FALSE]

trainingV3 <- myTraining
for(i in 1:length(myTraining)) {
    if( sum( is.na( myTraining[, i] ) ) /nrow(myTraining) >= .7) {
        for(j in 1:length(trainingV3)) {
            if( length( grep(names(myTraining[i]), names(trainingV3)[j]) ) == 1)  {
                trainingV3 <- trainingV3[ , -j]
            }   
        } 

myTraining <- trainingV3
rm(trainingV3)
clean1 <- colnames(myTraining)
clean2 <- colnames(myTraining[, -58])  
myTesting <- myTesting[clean1]         
testing <- testing[clean2]             

dim(myTesting)
for (i in 1:length(testing) ) {
    for(j in 1:length(myTraining)) {
        if( length( grep(names(myTraining[i]), names(testing)[j]) ) == 1)  {
            class(testing[j]) <- class(myTraining[i])
        }      
    }      
}

testing <- rbind(myTraining[2, -58] , testing)
testing <- testing[-1,]

library(rattle)

# Step 5 :  making Predictions using Decision Tree

modFitA1 <- rpart(classe ~ ., data=myTraining, method="class")
fancyRpartPlot(modFitA1)

predictionsA1 <- predict(modFitA1, myTesting, type = "class")
cmtree <- confusionMatrix(predictionsA1, myTesting$classe)
cmtree

# prediction with Random Forest

modFitB1 <- randomForest(classe ~ ., data=myTraining)
predictionB1 <- predict(modFitB1, myTesting, type = "class")
cmrf <- confusionMatrix(predictionB1, myTesting$classe)
cmrf

onfusion Matrix and Statistics
## 
##           Reference
## Prediction    A    B    C    D    E
##          A 2231    2    0    0    0
##          B    1 1516    0    0    0
##          C    0    0 1367    3    0
##          D    0    0    1 1282    1
##          E    0    0    0    1 1441
## 
## Overall Statistics
##                                           
##                Accuracy : 0.9989          
##                  95% CI : (0.9978, 0.9995)
##     No Information Rate : 0.2845          
##     P-Value [Acc > NIR] : < 2.2e-16       
##                                           
##                   Kappa : 0.9985          
##  Mcnemar's Test P-Value : NA              
## 
## Statistics by Class:
## 
##                      Class: A Class: B Class: C Class: D Class: E
## Sensitivity            0.9996   0.9987   0.9993   0.9969   0.9993
## Specificity            0.9996   0.9998   0.9995   0.9997   0.9998
## Pos Pred Value         0.9991   0.9993   0.9978   0.9984   0.9993
## Neg Pred Value         0.9998   0.9997   0.9998   0.9994   0.9998
## Prevalence             0.2845   0.1935   0.1744   0.1639   0.1838
## Detection Rate         0.2843   0.1932   0.1742   0.1634   0.1837
## Detection Prevalence   0.2846   0.1933   0.1746   0.1637   0.1838
## Balanced Accuracy      0.9996   0.9993   0.9994   0.9983   0.9996


# Prediction with Generalized Boosted Rgression

fitControl <- trainControl(method = "repeatedcv",
                           number = 5,
                           repeats = 1)

gbmFit1 <- train(classe ~ ., data=myTraining, method = "gbm",
                 trControl = fitControl,
                 verbose = FALSE)

gbmFinMod1 <- gbmFit1$finalModel

gbmPredTest <- predict(gbmFit1, newdata=myTesting)
gbmAccuracyTest <- confusionMatrix(gbmPredTest, myTesting$classe)
gbmAccuracyTest


# Step 6: Testing

predictionB2 <- predict(modFitB1, testing, type = "class")
predictionB2
