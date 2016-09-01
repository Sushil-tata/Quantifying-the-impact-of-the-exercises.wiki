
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
#Summarizing the information
# Dependent Variable Used : classe; classe 
summary(Main_Data_Train$classe)
#  A    B    C    D    E 
#5580 3797 3422 3216 3607 
library(caret)
set.seed(3388)
inTrain <- createDataPartition(Main_Data_Train$classe, p=0.7, list=FALSE)
myTraining <- Main_Data_Train[inTrain, ]
myTesting <- Main_Data_Train[-inTrain, ]
dim(myTraining); #[1] 13737   160
dim(myTesting)#[1] 5885  160
head(myTraining)# NA in a large no of coloumns 
#the first coloumn is a serial No 
#Data Cleaning
# List wise deletion of missing values
#myTraining1 <- myTraining[complete.cases(myTraining),]
myTraining1<-myTraining[ , ! apply( myTraining , 2 , function(x) any(is.na(x)) ) ]
dim(myTraining)
# Should not be doing list wise deletion as at least one column contains "NA" and
# henceit results in zero noof rows.
install.packages("mlbench")
library(mlbench)
install.packages("doMC")
library(doMC)
registerDoMC(cores=4)
control<-trainControl(method="repeatedcv", number=10,repeats=3)
model<-train(classe~.,data=myTraining1, method="lvq",preprocess="scale",trainCOntrol=control)
importance <- varImp(model, scale=FALSE)
print(importance)




