library(dplyr)
library(scales)
library(ggplot2)
library(plotly)
library(readr)
library(rpart)
library(pROC)
library(rpart.plot)
library(caret)
library('Amelia')
library(mlbench)
library('Boruta')
library('randomForest')
library('mice')
library(VIM)
library('DMwR')
library('fastAdaboost')
library('xgboost')
library(MLmetrics)


HR_comma_sep <- read_csv("~/Utexas GD/Keep/HR_comma_sep_Final.csv")

HR_comma_sep %>% group_by(salary) %>% summarise(count = n())

HR_comma_sep %>% group_by(department) %>% summarise(count = n())

counts <- table(HR_comma_sep$left,HR_comma_sep$department)
barplot(counts, main="Attrition by Department",
        xlab="Department", col=c("darkblue","red"),
        legend = rownames(counts), beside=TRUE)

counts <- table(HR_comma_sep$left,HR_comma_sep$time_spend_company)
barplot(counts, main="Attrition by Time spent",
        xlab="Department", col=c("darkblue","red"),
        legend = rownames(counts), beside=TRUE)

HR_comma_sep$salary <- factor(HR_comma_sep$salary, levels=c("low","medium","high"))

addmargins(table(HR_comma_sep$salary,HR_comma_sep$promotion_last_5years))


prop.table(with(HR_comma_sep$salary,HR_comma_sep$promotion_last_5years),margin = 1)

hist(HR_comma_sep$time_spend_company)

#Plot of densities across a categorical variable
g = ggplot(HR_comma_sep) + geom_density(aes(HR_comma_sep$last_evaluation,HR_comma_sep$satisfaction_level,fill = "red"))  +
  geom_point(alpha = 0.05, color = "orange") + facet_wrap(~department)
g

hist(HR_comma_sep$satisfaction_level)

#View table in %s
prop.table(table(HR_comma_sep$department,HR_comma_sep$left),margin = 2)


#Check distribution of 2 variables
g = ggplot(HR_comma_sep,(aes(last_evaluation, satisfaction_level))) +
  geom_point(alpha = 0.05, color = "orange") +
  facet_wrap( ~ left, ncol = 2)

ggplotly(g)

n <- nrow(HR_comma_sep)
idx <- sample(n, n * .66)

HR_comma_sep$left = factor(HR_comma_sep$left, labels = c("Remain", "Left"))

train <- HR_comma_sep[idx, ]
test <- HR_comma_sep[-idx, ]

tree <- rpart(left ~ ., data = train)

res <- predict(tree, test)

auc(as.numeric(test$left) - 1, res[,2])

rpart.plot(tree, type = 2, fallen.leaves = F, cex = 1, extra = 2)

fitControl <- trainControl(method = "repeatedcv",
                           number = 10,
                           repeats = 10,
                           classProbs = TRUE,
                           summaryFunction = twoClassSummary)


tree1 = train (y = train$left,
               x = train[,-c(7)],
               method = "rpart",
               tuneLength=20,
               metric="ROC",
               trControl = fitControl)
summary(tree1$finalModel)
# This still results in Error: could not find function "predict.rpart":
model.tree1 <- predict.rpart(tree1$finalModel, newdata = testing)
# Explicitly calling predict.rpart from the rpart package works:
rpart:::predict.rpart(object = tree1$finalModel, 
                      newdata = testing, 
                      type = "class") 

linreg = lm(left~.,data = train)

####################################################

#       LENDING CLUB LOAN DATA

####################################################

#install.packages('RSQLite')
setwd("~/Downloads/Mission DS/lending-club-loan-data")
library("RSQLite")
# connect to the sqlite file
con = dbConnect(RSQLite::SQLite(), dbname="database.sqlite")

alltables = dbListTables(con)

loan_data = dbGetQuery(con,'select * from loan' )

dbDisconnect(con)

#aggr_plot <- aggr(loan_data, col=c('navyblue','red'), numbers=TRUE, sortVars=TRUE, labels=names(data), cex.axis=.7, gap=3, ylab=c("Histogram of missing data","Pattern"))

#tempData <- mice(loan_data,m=5,maxit=50,meth='pmm',seed=500)
#summary(tempData)


# load dataset
# create a missing map
#missmap(loan_data[sample(nrow(loan_data),10000),21:40], col=c("black", "grey"), legend=FALSE)

sum(is.na(loan_data$desc))

missing = data.frame(apply(loan_data,2,function(x) {sum(is.na(x))}))
rownames(missing) = NULL

missing$columns = names(loan_data)
names(missing) = c("missing_values","columns")

nrow(loan_data)

missing$perct = missing$missing_values/887383
plot(missing$perct)
missing = subset(missing,perct < 0.05)
nrow(missing)
keeps = missing$columns
loan_data = loan_data[keeps]
nrow(subset(missing,missing_values == 0))

#Cleaning data
loan_data$int_rate = sapply(loan_data$int_rate,function(x){return (trimws(gsub('%','',x)))})
loan_data$int_rate = as.numeric(loan_data$int_rate)
loan_data$zip_code = sapply(loan_data$zip_code,function(x){return (substr(x,1,3))})
loan_data$zip_code = as.numeric(loan_data$zip_code)
loan_data$revol_util = sapply(loan_data$revol_util,function(x){return (trimws(gsub('%','',x)))})
loan_data$revol_util = as.numeric(loan_data$revol_util)

loan_data$id = NULL
loan_data$url = NULL
loan_data$title = NULL
loan_data$member_id = NULL
loan_data$index = NULL

#Converting categorical variables to factors
cat = data.frame(sapply(loan_data,class))
rownames(cat) = NULL
cat$column = names(loan_data)
names(cat) = c("class","column")
cat_cols = subset(cat,class == "character")$column
num_cols = subset(cat,class == "numeric")$column

loan_data[,cat_cols] = data.frame(apply(loan_data[,cat_cols], 2, as.factor))

date_cols = c("issue_d","last_pymnt_d","last_credit_pull_d","earliest_cr_line")
loan_data = loan_data[ , -which(names(loan_data) %in% date_cols)]


#removing NAs

#NAremloandata <- mice(loan_data,m=5,maxit=5,meth='rf',seed=500)
#summary(tempData)


NAremloandata = na.omit(loan_data)


#Create column for bad loans

bad_loans<-c("Charged Off ","Default","Does not meet the credit policy. Status:Charged Off","In Grace Period","Default Receiver","Late (16-30 days)","Late (31-120 days)")
#Bad loans are 1
NAremloandata$loan_category<-ifelse(NAremloandata$loan_status %in% bad_loans,1,0)
NAremloandata$loan_category<-factor(NAremloandata$loan_category)
NAremloandata$loan_status = NULL

###################################
#####Data prepared for modelling###
###################################

set.seed(5)
boruta.train <- Boruta(loan_category~., data = NAremloandata[sample(nrow(NAremloandata),5000),], doTrace = 2)

plot(boruta.train, xlab = "", xaxt = "n")
lz<-lapply(1:ncol(boruta.train$ImpHistory),function(i)
  boruta.train$ImpHistory[is.finite(boruta.train$ImpHistory[,i]),i])
names(lz) <- colnames(boruta.train$ImpHistory)
Labels <- sort(sapply(lz,median))
axis(side = 1,las=2,labels = names(Labels),
       at = 1:ncol(boruta.train$ImpHistory), cex.axis = 0.7)

final.boruta <- TentativeRoughFix(boruta.train)
print(final.boruta)

boruta.df <- attStats(final.boruta)
class(boruta.df)
print(boruta.df)

boruta_keep = getSelectedAttributes(final.boruta, withTentative = F)
boruta_keep = c(boruta_keep,'loan_category')




rf = randomForest(loan_category~., data = NAremloandata[sample(nrow(NAremloandata),20000),],importance = T)
varImpPlot(rf)

rf_boruta = randomForest(loan_category~., data = NAremloandata[sample(nrow(NAremloandata),20000),boruta_keep],importance = T)
varImpPlot(rf_boruta)


#SMOTEing the data

smoted <- SMOTE(loan_category ~ ., NAremloandata[sample(nrow(NAremloandata),50000),], perc.over = 1000,perc.under=100)
prop.table(table(smoted$loan_category,smoted$loan_category))

temp = smoted

smoted = smoted[sample(nrow(smoted),1000),]

#metrics function

metrics <- function(data, lev = NULL, model = NULL) {
  f1_val <- F1_Score(y_pred = data$pred, y_true = data$obs, positive = lev[1])
  recall <- Recall(y_pred = data$pred, y_true = data$obs, positive = lev[1])
  precision <- Precision(y_pred = data$pred, y_true = data$obs, positive = lev[1])
  accuracy <- Accuracy(y_pred = data$pred, y_true = data$obs)
  auc <- AUC(y_pred = data$pred, y_true = data$obs)
  c(F1 = f1_val, Recall = recall, Precision = precision, Accuracy = accuracy, AUC = auc)
}


# prepare training scheme
control <- trainControl(method="cv", number=5,summaryFunction = metrics)
# CART
set.seed(7)
fit.cart <- train(loan_category ~ ., smoted, method="rpart", metric = "Recall",tuneLength=10,  trControl=control)

fit.rpart2 <- train(loan_category ~ ., smoted, method="rpart2", metric = "Recall",tuneLength=10,  trControl=control)


# LDA
set.seed(7)
#fit.lda <- train(loan_category ~ ., NAremloandata, method="lda", trControl=control)
# SVM
set.seed(7)
#fit.svm <- train(loan_category ~ ., NAremloandata, method="svmRadial", trControl=control)
# kNN
set.seed(7)
fit.knn <- train(loan_category ~ ., smoted, method="knn", preProc=c("center", "scale"),tuneLength=10, trControl=control, metric = "Recall")
# Random Forest
set.seed(7)
fit.rf <- train(loan_category ~ ., smoted, method="rf",metric = "Recall",tuneLength=10, trControl=control)
#fit.ada = train(loan_category ~ ., smoted, method="adaboost", metric = "Recall",tuneLength=10, trControl=control)
fit.xgb = train(loan_category ~ ., smoted, method="xgbLinear", metric = "Recall",tuneLength=10, trControl=control)

# Logistic Regression
fit.glm <- train(loan_category ~ ., smoted, method="glm",metric = "Recall", tuneLength=10, trControl=control)
# GLMNET
fit.glmnet <- train(loan_category ~ ., smoted, method="glmnet", metric = "Recall",tuneLength=10, preProc=c("center", "scale"), trControl=control)

# collect resamples
results <- resamples(list(CART=fit.cart,KNN=fit.knn, RF=fit.rf, xgb = fit.xgb, logistic = fit.glm, glmnet = fit.glmnet,rpart2 = fit.rpart2))
scales <- list(x=list(relation="free"), y=list(relation="free"))
bwplot(results, scales=scales)



