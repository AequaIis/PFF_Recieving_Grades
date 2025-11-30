################################
###### 447 Final Project #######
# Spencer Hunt, Austin Coulter #
####      4/26/23           ####
################################
# Note: Variables were added and taken out from different data frames, so for replication, 
# make sure each data frame is using the correct variables

### Packages ##############
install.packages(c('glmnet', 'ISLR', 'caret','dplyr','ggplot2', 'class'))
library(dplyr)
library(caret)
library(ISLR)
library(glmnet)
library(ggplot2)
library(class)

### Before running this code, delete player ID, team name, franchise ID, and grades_pass_block
data = filter(receiving_summery_data, receptions >= 20)
data2 <- data[,-c(1,6,7,11,15,16,17,19,23,28,30,35)]
data3 = data2[,-c(1)]
#### Data Visualization ############################################################
plot(data2$grades_pass_route~data2$yards)
pairs(data2)
pairs(data_sig)

dmat <- as.matrix(data_class)
heatmap(dmat, Colv = NA, Rowv = NA, scale = "column")

hist(data2$grades_pass_route)
hist(data2$yards)
hist(data2$avoided_tackles)
hist(data2$drops)
hist(data2$first_downs)
hist(data2$fumbles)
hist(data2$yprr)

####################################################################################

### Variable Selection
model = lm(grades_pass_route~., data = data2)
summary(model)

model2 = lm(grades_pass_route~avoided_tackles+drops+first_downs+fumbles+yards+yprr, data = data2)
summary(model2)

# data frame with significant variables
data_sig = data2[,c(11,4,8,9,10,25,29)]

### Modeling the data ##############################################################
### Multiple Linear Regression
mse = c()
for(i in 1:1000){
  train = sample(1:dim(data_sig)[1], dim(data_sig)[1] / 2)
  test <- -train
  data.train <- data_sig[train, ]
  data.test <- data_sig[test, ]
  fit.lm <- lm(grades_pass_route ~ ., data = data.train) 
  pred.lm <- predict(fit.lm, data.test)
  mse[i] <- mean((pred.lm - data.test$grades_pass_route)^2)
}
mean(mse) #19.655

mse = c()
for(i in 1:1000){
  train = sample(1:dim(data3)[1], dim(data3)[1] / 2)
  test <- -train
  data.train <- data3[train, ]
  data.test <- data3[test, ]
  fit.lm <- lm(grades_pass_route ~ ., data = data.train) 
  pred.lm <- predict(fit.lm, data.test)
  mse[i] <- mean((pred.lm - data.test$grades_pass_route)^2)
}
mean(mse) #23.975

### Test on 2021 data #####
mse = c()
for(i in 1:1000){
  train = sample(1:dim(data3)[1], dim(data3)[1] / 2)
  test <- sample(1:dim(data3_2021)[1], dim(data3_2021)[1] / 2)
  data.train <- data3[train, ]
  data.test <- data3_2021[test, ]
  fit.lm <- lm(grades_pass_route ~ ., data = data.train) 
  pred.lm <- predict(fit.lm, data.test)
  mse[i] <- mean((pred.lm - data.test$grades_pass_route)^2)
}
mean(mse) #22.654

#### Ridge regression ###
# All Variables
mser = c() 
for(i in 1:1000){
  train = sample(1:dim(data3)[1], dim(data3)[1] / 2)
  test <- -train
  data.train <- data3[train, ]
  data.test <- data3[test, ]
  train.mat <- model.matrix(grades_pass_route ~ ., data = data.train)[,-1]
  test.mat <- model.matrix(grades_pass_route ~ ., data = data.test)[,-1]
  fit.ridge <- glmnet(train.mat, data.train$grades_pass_route, alpha = 0)
  cv.ridge <- cv.glmnet(train.mat, data.train$grades_pass_route, alpha = 0)
  bestlam.ridge <- cv.ridge$lambda.min
  bestlam.ridge
  pred.ridge <- predict(fit.ridge, s = bestlam.ridge, newx = test.mat)
  mser[i] <- mean((pred.ridge - data.test$grades_pass_route)^2)
}
mean(mser) #21.95

# Significant variables
mser = c()
for(i in 1:1000){
  train = sample(1:dim(data_sig)[1], dim(data_sig)[1] / 2)
  test <- -train
  data.train <- data_sig[train, ]
  data.test <- data_sig[test, ]
  train.mat <- model.matrix(grades_pass_route ~ ., data = data.train)[,-1]
  test.mat <- model.matrix(grades_pass_route ~ ., data = data.test)[,-1]
  fit.ridge <- glmnet(train.mat, data.train$grades_pass_route, alpha = 0)
  cv.ridge <- cv.glmnet(train.mat, data.train$grades_pass_route, alpha = 0)
  bestlam.ridge <- cv.ridge$lambda.min
  bestlam.ridge
  pred.ridge <- predict(fit.ridge, s = bestlam.ridge, newx = test.mat)
  mser[i] <- mean((pred.ridge - data.test$grades_pass_route)^2)
}
mean(mser) #21.099

### Test on 2021 data ###
mser = c() 
for(i in 1:1000){
  train = sample(1:dim(data3)[1], dim(data3)[1] / 2)
  test <- sample(1:dim(data3_2021)[1], dim(data3_2021)[1] / 2)
  data.train <- data3[train, ]
  data.test <- data3_2021[test, ]
  train.mat <- model.matrix(grades_pass_route ~ ., data = data.train)[,-1]
  test.mat <- model.matrix(grades_pass_route ~ ., data = data.test)[,-1]
  fit.ridge <- glmnet(train.mat, data.train$grades_pass_route, alpha = 0)
  cv.ridge <- cv.glmnet(train.mat, data.train$grades_pass_route, alpha = 0)
  bestlam.ridge <- cv.ridge$lambda.min
  bestlam.ridge
  pred.ridge <- predict(fit.ridge, s = bestlam.ridge, newx = test.mat)
  mser[i] <- mean((pred.ridge - data.test$grades_pass_route)^2)
}
mean(mser) #21.927

#### Lasso Regression
#All Variables
msel = c()
for(i in 1:1000){
  train = sample(1:dim(data3)[1], dim(data3)[1] / 2)
  test <- -train
  data.train <- data3[train, ]
  data.test <- data3[test, ]
  train.mat <- model.matrix(grades_pass_route ~ ., data = data.train)[,-1]
  test.mat <- model.matrix(grades_pass_route ~ ., data = data.test)[,-1]
  fit.lasso <- glmnet(train.mat, data.train$grades_pass_route, alpha = 1)
  cv.lasso <- cv.glmnet(train.mat, data.train$grades_pass_route, alpha = 1)
  bestlam.lasso <- cv.lasso$lambda.min
  bestlam.lasso
  pred.lasso <- predict(fit.lasso, s = bestlam.lasso, newx = test.mat)
  msel[i] <- mean((pred.lasso - data.test$grades_pass_route)^2)
}
mean(msel) #21.557
# Significant Variables
msel = c()
for(i in 1:1000){
  train = sample(1:dim(data_sig)[1], dim(data_sig)[1] / 2)
  test <- -train
  data.train <- data_sig[train, ]
  data.test <- data_sig[test, ]
  train.mat <- model.matrix(grades_pass_route ~ ., data = data.train)[,-1]
  test.mat <- model.matrix(grades_pass_route ~ ., data = data.test)[,-1]
  fit.lasso <- glmnet(train.mat, data.train$grades_pass_route, alpha = 1)
  cv.lasso <- cv.glmnet(train.mat, data.train$grades_pass_route, alpha = 1)
  bestlam.lasso <- cv.lasso$lambda.min
  bestlam.lasso
  pred.lasso <- predict(fit.lasso, s = bestlam.lasso, newx = test.mat)
  msel[i] <- mean((pred.lasso - data.test$grades_pass_route)^2)
}
mean(msel) #21.119

### Test on 2021 data ###
msel = c()
for(i in 1:1000){
  train = sample(1:dim(data3)[1], dim(data3)[1] / 2)
  test <- sample(1:dim(data3_2021)[1], dim(data3_2021)[1] / 2)
  data.train <- data3[train, ]
  data.test <- data3_2021[test, ]
  train.mat <- model.matrix(grades_pass_route ~ ., data = data.train)[,-1]
  test.mat <- model.matrix(grades_pass_route ~ ., data = data.test)[,-1]
  fit.lasso <- glmnet(train.mat, data.train$grades_pass_route, alpha = 1)
  cv.lasso <- cv.glmnet(train.mat, data.train$grades_pass_route, alpha = 1)
  bestlam.lasso <- cv.lasso$lambda.min
  bestlam.lasso
  pred.lasso <- predict(fit.lasso, s = bestlam.lasso, newx = test.mat)
  msel[i] <- mean((pred.lasso - data.test$grades_pass_route)^2)
}
mean(msel) #20.893


### Lasso regression coefficients and probability of selection ####################
# All Variables
B = 1000
lasso01mat<-c()
lassobetamat<-c()
mse.lasso<-c()

for(b in 1:B)
{
  set.seed(b)
  print(paste("Iteration #", b, sep=""))
  train = sample(1:dim(data3)[1], dim(data3)[1]/2)
  test <- -train
  data3.train <- data3[train, ]
  data3.test <- data3[test, ]
  
  train.mat <- model.matrix(grades_pass_route ~ ., data = data3.train)[,-1]
  test.mat <- model.matrix(grades_pass_route ~ ., data = data3.test)[,-1]
  
  #alpha = 1 corresponds to the lasso regression
  fit.lasso <- glmnet(train.mat, data3.train$grades_pass_route, alpha = 1)
  cv.lasso <- cv.glmnet(train.mat, data3.train$grades_pass_route, alpha = 1)
  bestlam.lasso <- cv.lasso$lambda.min
  bestlam.lasso
  
  pred.lasso <- predict(fit.lasso, s = bestlam.lasso, newx = test.mat)
  mse.lasso[b] <- mean((pred.lasso - data3.test$grades_pass_route)^2)
  
  #List of selected/dropped variables with their respective beta estimates
  beta.lasso <- predict(fit.lasso, s = bestlam.lasso, type = "coefficients")
  lassobetamat <- rbind(lassobetamat, beta.lasso[-1,1])
  
  #Convert the variables to 0 (not selected) or 1 (selected)
  lasso01 <- as.integer(abs(beta.lasso[-1,1]) > 0)
  lasso01mat <- rbind(lasso01mat, lasso01)
}
colnames(lasso01mat) <- colnames(data3)[-10]
colnames(lassobetamat) <- colnames(data3)[-10]

#Showing the probability of selecting each predictor for the Lasso
colMeans(lasso01mat)

#Showing the mean of the beta coefficients for each predictor for the Lasso
colMeans(lassobetamat)

#Mean of the MSE values
mean(mse.lasso) #21.628

##########################################################################################
sig_model = lm(grades_pass_route~. , data = data_sig[,-8])
summary(final_model)

pred = predict(sig_model)
C = abs(pred - data2$grades_pass_route)

class = ifelse(C <= 3, 1,0)
sum(class)

data_class = data.frame(data_sig[,-1], class)

boxplot(data2$grades_pass_route~class)

####### Positional factor analysis ###############

data.WR = filter(data2, position == "WR")
data.TE = filter(data2, position == "TE")
data.RB = filter(data2, position == "HB")
data.WR = data.WR[,-1]
data.TE = data.TE[,-1]
data.RB = data.RB[,-1]

WR.fit = lm(grades_pass_route~.,data = data.WR)
summary(WR.fit)
WR.sig = data.frame(data.WR$grades_pass_route,data.WR$avoided_tackles,data.WR$drops,data.WR$first_downs,data.WR$fumbles,data.WR$yards,data.WR$yprr)

TE.fit = lm(grades_pass_route~.,data = data.TE)
summary(TE.fit)
TE.sig = data.frame(data.TE$player_game_count,data.TE$avoided_tackles,data.TE$contested_receptions,data.TE$drops,data.TE$first_downs,data.TE$fumbles,data.TE$penalties,data.TE$touchdowns,data.TE$yards,data.TE$yards_per_reception,data.TE$yprr)

RB.fit = lm(grades_pass_route~.,data = data.RB)
summary(RB.fit)
RB.sig = data.frame(data.RB$fumbles,data.RB$yards_after_catch,data.RB$yards_after_catch_per_reception)

### WR PC Regression ################################
pr.out.wr=prcomp(data.WR[,-10], scale=TRUE)
names(pr.out.wr)
dim(pr.out.wr$x)

pr.out.wr$rotation
biplot(pr.out.wr, scale=0)
pr.out.wr$x
pr.out.wr$sdev
pr.var.wr=pr.out.wr$sdev^2
pr.var.wr
pve.wr=pr.var.wr/sum(pr.var.wr)
pve.wr
plot(pve.wr, xlab="Principal Component", ylab="Proportion of Variance Explained", ylim=c(0,1),type='b')
plot(cumsum(pve.wr), xlab="Principal Component", ylab="Cumulative Proportion of Variance Explained", ylim=c(0,1),type='b')

data_pc2.wr <-  as.matrix(scale(data.WR[,-10]))%*%pr.out.wr$rotation
data_pc2.wr = data.frame(data_pc2.wr)
plot(data_pc2.wr$PC1, data_pc2.wr$PC2)

datapc2.wr = data.frame(data_pc2.wr, data.WR$grades_pass_route)
mse = c()
for(i in 1:1000){
  train = sample(1:dim(datapc2.wr)[1], dim(datapc2.wr)[1] / 2)
  test <- -train
  data.train <- datapc2.wr[train, ]
  data.test <- datapc2.wr[test, ]
  fit.lm.wr <- lm(data.WR.grades_pass_route ~., data = datapc2.wr) 
  pred.lm.wr <- predict(fit.lm.wr, data.test)
  mse[i] <- mean((pred.lm.wr - data.test$data.WR.grades_pass_route)^2)
}
mean(mse) #3.916

### TE PC Regression #####################
pr.out.TE=prcomp(data.TE[,-10], scale=TRUE)
names(pr.out.TE)
dim(pr.out.TE$x)

pr.out.TE$rotation
biplot(pr.out.TE, scale=0)
pr.out.TE$x
pr.out.TE$sdev
pr.var.TE=pr.out.TE$sdev^2
pr.var.TE
pve.TE=pr.var.TE/sum(pr.var.TE)
pve.TE
plot(pve.TE, xlab="Principal Component", ylab="Proportion of Variance Explained", main = "TE", ylim=c(0,1),type='b')
plot(cumsum(pve.TE), xlab="Principal Component", ylab="Cumulative Proportion of Variance Explained", main = "TE", ylim=c(0,1),type='b')

data_pc2.TE <-  as.matrix(scale(data.TE[,-10]))%*%pr.out.TE$rotation
data_pc2.TE = data.frame(data_pc2.TE)
plot(data_pc2.TE$PC1, data_pc2.TE$PC2)

datapc2.TE = data.frame(data_pc2.TE, data.TE$grades_pass_route)
mse = c()
for(i in 1:1000){
  train = sample(1:dim(datapc2.TE)[1], dim(datapc2.TE)[1] / 2)
  test <- -train
  data.train <- datapc2.TE[train, ]
  data.test <- datapc2.TE[test, ]
  fit.lm.TE <- lm(data.TE.grades_pass_route ~., data = datapc2.TE) 
  pred.lm.TE <- predict(fit.lm.TE, data.test)
  mse[i] <- mean((pred.lm.TE - data.test$data.TE.grades_pass_route)^2)
}
mean(mse) #1.326

mse = c()
for(i in 1:1000){
  train = sample(1:dim(datapc2.TE)[1], dim(datapc2.TE[1]) / 2)
  test <- -train
  data.train <- datapc2.TE[train, ]
  data.test <- datapc2.TE[test, ]
  fit.lm.TE <- lm(data.TE.grades_pass_route ~PC1+PC2+PC3+PC5+PC6+PC7+PC10+PC11+PC13+PC15+PC16+PC17+PC11+PC23+PC25, data = datapc2.TE[,-29]) 
  pred.lm.TE <- predict(fit.lm.TE, data.test)
  mse[i] <- mean((pred.lm.TE - data.test$data.TE.grades_pass_route)^2)
}
mean(mse) #2.729
### RB PC Regression #####################
pr.out.RB=prcomp(data.RB[,-10], scale=TRUE)
names(pr.out.RB)
dim(pr.out.RB$x)

pr.out.RB$rotation
biplot(pr.out.RB, scale=0)
pr.out.RB$x
pr.out.RB$sdev
pr.var.RB=pr.out.RB$sdev^2
pr.var.RB
pve.RB=pr.var.RB/sum(pr.var.RB)
pve.RB
plot(pve.RB, xlab="Principal Component", ylab="Proportion of Variance Explained", main = "RB", ylim=c(0,1),type='b')
plot(cumsum(pve.RB), xlab="Principal Component", ylab="Cumulative Proportion of Variance Explained", main = "RB", ylim=c(0,1),type='b')

data_pc2.RB <-  as.matrix(scale(data.RB[,-10]))%*%pr.out.RB$rotation
data_pc2.RB = data.frame(data_pc2.RB)
plot(data_pc2.RB$PC1, data_pc2.RB$PC2)

datapc2.RB = data.frame(data_pc2.RB, data.RB$grades_pass_route)
mse = c()
for(i in 1:1000){
  train = sample(1:dim(datapc2.RB)[1], dim(datapc2.RB)[1] / 2)
  test <- -train
  data.train <- datapc2.RB[train, ]
  data.test <- datapc2.RB[test, ]
  fit.lm.RB <- lm(data.RB.grades_pass_route ~., data = datapc2.RB) 
  pred.lm.RB <- predict(fit.lm.RB, data.test)
  mse[i] <- mean((pred.lm.RB - data.test$data.RB.grades_pass_route)^2)
}
mean(mse) #16.809

### WR PC model
PCmodel.wr = lm(data.WR.grades_pass_route ~PC1+PC2+PC3+PC4+PC5+PC6+PC7+PC8+PC11+PC12+PC14+PC16+PC18+PC19+PC21+PC22+PC23+PC24+PC26, data = datapc2.wr[,-29])
summary(PCmodel.wr)
PCApredict.wr = predict(PCmodel.wr)

Cpc.wr = abs(PCApredict.wr - data.WR$grades_pass_route)
classpc.wr = ifelse(Cpc.wr <= 3, 1,0)
CR.wr = sum(classpc.wr)/111 # 85.586% prediction accuracy
CR.wr

PCmodel.wr2 = lm(data.WR.grades_pass_route ~., data = datapc2.wr[,-29])
summary(PCmodel.wr2)
PCApredict.wr2 = predict(PCmodel.wr2)

Cpc.wr2 = abs(PCApredict.wr2 - data.WR$grades_pass_route)
classpc.w2r = ifelse(Cpc.wr2 <= 3, 1,0)
CR.wr2 = sum(classpc.wr2)/111 # 87.387% prediction accuracy
CR.wr2

### TE PC model
PCmodel.TE = lm(data.TE.grades_pass_route ~., data = datapc2.TE[,-29])
summary(PCmodel.TE)
PCApredict.TE = predict(PCmodel.TE)

Cpc.TE = abs(PCApredict.TE - data.TE$grades_pass_route)
classpc.TE = ifelse(Cpc.TE <= 3, 1,0)
CR.TE = sum(classpc.TE)/46 #95.652% prediction accuracy
CR.TE

PCmodel.TE2 = lm(data.TE.grades_pass_route ~PC1+PC2+PC3+PC5+PC6+PC7+PC10+PC11+PC13+PC15+PC16+PC17+PC11+PC23+PC25, data = datapc2.TE[,-29])
summary(PCmodel.TE2)
PCApredict.TE2 = predict(PCmodel.TE2)

Cpc.TE2 = abs(PCApredict.TE2 - data.TE$grades_pass_route)
classpc.TE2 = ifelse(Cpc.TE2 <= 3, 1,0)
CR.TE2 = sum(classpc.TE2)/46 #91.304% prediction accuracy
CR.TE2

### RB PC model
PCmodel.RB = lm(data.RB.grades_pass_route ~., data = datapc2.RB)
summary(PCmodel.RB)
PCApredict.RB = predict(PCmodel.RB)

Cpc.RB = abs(PCApredict.RB - data.RB$grades_pass_route)
classpc.RB = ifelse(Cpc.RB <= 3, 1,0)
CR.RB = sum(classpc.RB)/49 #40.816% prediction accuracy
CR.RB

##### PCA ####################################################################################
#Significant Varaiables
pr.out=prcomp(data_sig[,-8], scale=TRUE)
names(pr.out)
dim(pr.out$x)

pr.out$rotation
biplot(pr.out, scale=0)
pr.out$x
pr.out$sdev
pr.var=pr.out$sdev^2
pr.var
pve=pr.var/sum(pr.var)
pve
par(mfrow=c(1,2))
plot(pve, xlab="Principal Component", ylab="Proportion of Variance Explained", ylim=c(0,1),type='b')
plot(cumsum(pve), xlab="Principal Component", ylab="Cumulative Proportion of Variance Explained", ylim=c(0,1),type='b')

data_pc <-  as.matrix(scale(unsupervised[,-7]))%*%pr.out$rotation
data_pc = data.frame(data_pc)
plot(data_pc$PC1, data_pc$PC2)

#All Variables
pr.out=prcomp(data3[,-10], scale=TRUE)
names(pr.out)
dim(pr.out$x)

pr.out$rotation
biplot(pr.out, scale=0)
pr.out$x
pr.out$sdev
pr.var=pr.out$sdev^2
pr.var
pve=pr.var/sum(pr.var)
pve
par(mfrow=c(1,2))
plot(pve, xlab="Principal Component", ylab="Proportion of Variance Explained", ylim=c(0,1),type='b')
plot(cumsum(pve), xlab="Principal Component", ylab="Cumulative Proportion of Variance Explained", ylim=c(0,1),type='b')

data_pc2 <-  as.matrix(scale(data3[,-10]))%*%pr.out$rotation
data_pc2 = data.frame(data_pc2)
plot(data_pc2$PC1, data_pc2$PC2)

### PCA Modeling Grades for all pass catchers ###############################################
#All Variables
datapc = data.frame(data_pc, data3$grades_pass_route)
mse = c()
for(i in 1:1000){
  train = sample(1:dim(datapc)[1], dim(datapc)[1] / 2)
  test <- -train
  data.train <- datapc[train, ]
  data.test <- datapc[test, ]
  fit.lm <- lm(data3.grades_pass_route ~., data = datapc) 
  pred.lm <- predict(fit.lm, data.test)
  mse[i] <- mean((pred.lm - data.test$data3.grades_pass_route)^2)
}
mean(mse) #17.302

# significant Varaibles
datapc2 = data.frame(data_pc2, data3$grades_pass_route)
mse = c()
for(i in 1:1000){
  train = sample(1:dim(datapc2)[1], dim(datapc2)[1] / 2)
  test <- -train
  data.train <- datapc2[train, ]
  data.test <- datapc2[test, ]
  fit.lm <- lm(data3.grades_pass_route ~., data = datapc2) 
  pred.lm <- predict(fit.lm, data.test)
  mse[i] <- mean((pred.lm - data.test$data3.grades_pass_route)^2)
}
mean(mse) #14.472

mse = c()
for(i in 1:1000){
  train = sample(1:dim(datapc2)[1], dim(datapc2)[1] / 2)
  test <- -train
  data.train <- datapc2[train, ]
  data.test <- datapc2[test, ]
  fit.lm <- lm(data3.grades_pass_route ~PC1+PC2+PC3+PC5+PC6+PC7+PC9+PC10+PC11+PC12+PC15+PC16+PC17+PC24, data = datapc2) 
  pred.lm <- predict(fit.lm, data.test)
  mse[i] <- mean((pred.lm - data.test$data3.grades_pass_route)^2)
}
mean(mse) #14.701

### Model with the significant principal components
PCmodel = lm(data3.grades_pass_route ~PC1+PC2+PC3+PC5+PC6+PC7+PC9+PC10+PC11+PC12+PC15+PC16+PC17+PC24, data = datapc2)
summary(PCmodel)
PCApredict = predict(PCmodel)

PCmodel2 = PCmodel = lm(data3.grades_pass_route ~., data = datapc2)
summary(PCmodel2)
PCApredict2 = predict(PCmodel2)

Cpc = abs(PCApredict - data3$grades_pass_route)
classpc = ifelse(Cpc <= 3, 1,0)
CR = sum(classpc)/207 # 64.25% prediction accuracy

Cpc2 = abs(PCApredict2 - data3$grades_pass_route)
classpc2 = ifelse(Cpc2 <= 3, 1,0)
CR2 = sum(classpc2)/207 # 66.66% prediction accuracy

##### WR Lasso ######
B = 1000
lasso01mat.wr<-c()
lassobetamat.wr<-c()
mse.lasso.wr<-c()

for(b in 1:B)
{
  set.seed(b)
  print(paste("Iteration #", b, sep=""))
  train = sample(1:dim(data.WR)[1], dim(data.WR)[1]/2)
  test <- -train
  data.wr.train <- data.WR[train, ]
  data.wr.test <- data.WR[test, ]
  
  train.mat <- model.matrix(grades_pass_route ~ ., data = data.wr.train)[,-1]
  test.mat <- model.matrix(grades_pass_route ~ ., data = data.wr.test)[,-1]
  
  #alpha = 1 corresponds to the lasso regression
  fit.lasso <- glmnet(train.mat, data.wr.train$grades_pass_route, alpha = 1)
  cv.lasso <- cv.glmnet(train.mat, data.wr.train$grades_pass_route, alpha = 1)
  bestlam.lasso <- cv.lasso$lambda.min
  bestlam.lasso
  
  pred.lasso <- predict(fit.lasso, s = bestlam.lasso, newx = test.mat)
  mse.lasso.wr[b] <- mean((pred.lasso - data.wr.test$grades_pass_route)^2)
  
  #List of selected/dropped variables with their respective beta estimates
  beta.lasso.wr <- predict(fit.lasso, s = bestlam.lasso, type = "coefficients")
  lassobetamat.wr <- rbind(lassobetamat.wr, beta.lasso.wr[-1,1])
  
  #Convert the variables to 0 (not selected) or 1 (selected)
  lasso01 <- as.integer(abs(beta.lasso.wr[-1,1]) > 0)
  lasso01mat.wr <- rbind(lasso01mat.wr, lasso01)
}
colnames(lasso01mat.wr) <- colnames(data.WR)[-10]
colnames(lassobetamat.wr) <- colnames(data.WR)[-10]

#Showing the probability of selecting each predictor for the Lasso
colMeans(lasso01mat.wr)

#Showing the mean of the beta coefficients for each predictor for the Lasso
colMeans(lassobetamat.wr)

#Mean of the MSE values
mean(mse.lasso.wr) 

##### RB Lasso ######
B = 1000
lasso01mat.RB<-c()
lassobetamat.RB<-c()
mse.lasso.RB<-c()

for(b in 1:B)
{
  set.seed(b)
  print(paste("Iteration #", b, sep=""))
  train = sample(1:dim(data.RB)[1], dim(data.RB)[1]/2)
  test <- -train
  data.RB.train <- data.RB[train, ]
  data.RB.test <- data.RB[test, ]
  
  train.mat <- model.matrix(grades_pass_route ~ ., data = data.RB.train)[,-1]
  test.mat <- model.matrix(grades_pass_route ~ ., data = data.RB.test)[,-1]
  
  #alpha = 1 corresponds to the lasso regression
  fit.lasso <- glmnet(train.mat, data.RB.train$grades_pass_route, alpha = 1)
  cv.lasso <- cv.glmnet(train.mat, data.RB.train$grades_pass_route, alpha = 1)
  bestlam.lasso <- cv.lasso$lambda.min
  bestlam.lasso
  
  pred.lasso <- predict(fit.lasso, s = bestlam.lasso, newx = test.mat)
  mse.lasso.RB[b] <- mean((pred.lasso - data.RB.test$grades_pass_route)^2)
  
  #List of selected/dropped variables with their respective beta estimates
  beta.lasso.RB <- predict(fit.lasso, s = bestlam.lasso, type = "coefficients")
  lassobetamat.RB <- rbind(lassobetamat.RB, beta.lasso.RB[-1,1])
  
  #Convert the variables to 0 (not selected) or 1 (selected)
  lasso01 <- as.integer(abs(beta.lasso.RB[-1,1]) > 0)
  lasso01mat.RB <- rbind(lasso01mat.RB, lasso01)
}
colnames(lasso01mat.RB) <- colnames(data.RB)[-10]
colnames(lassobetamat.RB) <- colnames(data.RB)[-10]

#Showing the probability of selecting each predictor for the Lasso
colMeans(lasso01mat.RB)

#Showing the mean of the beta coefficients for each predictor for the Lasso
colMeans(lassobetamat.RB)

#Mean of the MSE values
mean(mse.lasso.RB) 

##### TE Lasso ######
B = 1000
lasso01mat.TE<-c()
lassobetamat.TE<-c()
mse.lasso.TE<-c()

for(b in 1:B)
{
  set.seed(b)
  print(paste("Iteration #", b, sep=""))
  train.TE = sample(1:dim(data.TE)[1], dim(data.TE)[1]/2)
  test.TE <- -train.TE
  data.TE.train <- data.TE[train.TE, ]
  data.TE.test <- data.TE[test.TE, ]
  
  train.mat.TE <- model.matrix(grades_pass_route ~ ., data = data.TE.train)[,-1]
  test.mat.TE <- model.matrix(grades_pass_route ~ ., data = data.TE.test)[,-1]
  
  #alpha = 1 corresponds to the lasso regression
  fit.lasso.TE <- glmnet(train.mat.TE, data.TE.train$grades_pass_route, alpha = 1)
  cv.lasso.TE <- cv.glmnet(train.mat.TE, data.TE.train$grades_pass_route, alpha = 1)
  bestlam.lasso.TE <- cv.lasso.TE$lambda.min
  bestlam.lasso.TE
  
  pred.lasso.TE <- predict(fit.lasso.TE, s = bestlam.lasso.TE, newx = test.mat.TE)
  mse.lasso.TE[b] <- mean((pred.lasso.TE - data.TE.test$grades_pass_route)^2)
  
  #List of selected/dropped variables with their respective beta estimates
  beta.lasso.TE <- predict(fit.lasso.TE, s = bestlam.lasso.TE, type = "coefficients")
  lassobetamat.TE <- rbind(lassobetamat.TE, beta.lasso.TE[-1,1])
  
  #Convert the variables to 0 (not selected) or 1 (selected)
  lasso01.TE <- as.integer(abs(beta.lasso.TE[-1,1]) > 0)
  lasso01mat.TE <- rbind(lasso01mat.TE, lasso01.TE)
}
colnames(lasso01mat.TE) <- colnames(data.TE)[-10]
colnames(lassobetamat.TE) <- colnames(data.TE)[-10]

#Showing the probability of selecting each predictor for the Lasso
colMeans(lasso01mat.TE)

#Showing the mean of the beta coefficients for each predictor for the Lasso
colMeans(lassobetamat.TE)

#Mean of the MSE values
mean(mse.lasso.TE) 

###########################################################

data2021 = filter(receiving_summary_2021, receptions >= 20)
data2.2021 <- data2021[,-c(1,6,7,11,15,16,17,19,23,28,30,35)]
data3.2021 = data2.2021[,-c(1)]
data.WR2021 = filter(data2.2021, position == "WR")
data.TE2021 = filter(data2.2021, position == "TE")
data.RB2021 = filter(data2.2021, position == "HB")
data.WR2021 = data.WR2021[,-1]
data.TE2021 = data.TE2021[,-1]
data.RB2021 = data.RB2021[,-1]

wr.model = lm(grades_pass_route~. , data = data.WR)
summary(wr.model)

pred = predict(wr.model, data.WR2021)
Cpc = abs(pred - data.WR2021$grades_pass_route)
classpc = ifelse(Cpc <= 3, 1,0)
CR = sum(classpc)/119  #78.9%

## WR 2021 test
mse = c()
for(i in 1:1000){
  train = sample(1:dim(data.WR)[1], dim(data.WR)[1] / 2)
  test <- sample(1:dim(data.WR2021)[1], dim(data.WR2021)[1] / 2)
  data.train <- data.WR[train, ]
  data.test <- data.WR2021[test, ]
  fit.lm <- lm(grades_pass_route ~ ., data = data.train) 
  pred.lm <- predict(fit.lm, data.test)
  mse[i] <- mean((pred.lm - data.test$grades_pass_route)^2)
}
mean(mse) #13.409

## TE 2021 test
#Note: n < p, therefore cant run properly
mse = c()
for(i in 1:1000){
  data.train <- data.TE
  data.test <- data.TE2021
  fit.lm <- lm(grades_pass_route ~ ., data = data.train) 
  pred.lm <- predict(fit.lm, data.test)
  mse[i] <- mean((pred.lm - data.test$grades_pass_route)^2)
}
mean(mse) #36.544

## RB 2021 test
#Note: n < p, therefore cant run properly
mse = c()
for(i in 1:1000){
  data.train <- data.RB
  data.test <- data.RB2021
  fit.lm <- lm(grades_pass_route ~ ., data = data.train) 
  pred.lm <- predict(fit.lm, data.test)
  mse[i] <- mean((pred.lm - data.test$grades_pass_route)^2)
}
mean(mse) #69.543
