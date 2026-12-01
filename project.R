library(haven)
setwd('C:/Users/khash/Desktop/Projects/Veteran')
data <- read_dta("38304-0001-Data.dta") 


# stats

average_emo <- mean(data$ADAMSEMO_MEAN)
average_emo

average_ces1 <- mean(data$CES_1)
average_ces1

average_ces2 <- mean(data$CES_2)
average_ces2

average_ces3 <- mean(data$CES_3)
average_ces3

average_ces4 <- mean(data$CES_4)
average_ces4

average_ces5 <- mean(data$CES_5)
average_ces5

average_ces6 <- mean(data$CES_6)
average_ces6

average_ces7 <- mean(data$CES_7)
average_ces7

data$CES_1 <- factor(data$CES_1)
data$CES_2 <- factor(data$CES_2)
data$CES_3 <- factor(data$CES_3)
data$CES_4 <- factor(data$CES_4)
data$CES_5 <- factor(data$CES_5)
data$CES_6 <- factor(data$CES_6)
data$CES_7 <- factor(data$CES_7)

# logistic reg

logit <- glm(ADAMSEMO_MEAN~CES_1 + CES_2+ CES_3+ CES_4+ CES_5+ CES_6+ CES_7, data = data, ) 
summary(logit)

# sort logit reg

coefficients <- coef(logit)[-1]
sorted_coefficients <- sort(abs(coefficients), decreasing = TRUE)
sorted_coefficients[1:5]

# ols reg

n <- nrow(data)
training_set_indices <- sample(1:n, size=round(n*0.9))
training_set <- data[training_set_indices,] 
test_set <- data[-training_set_indices, -1] 

ols <- glm(ADAMSEMO_MEAN ~ CES_1 + CES_2+ CES_3+ CES_4+ CES_5+ CES_6+ CES_7 + CES_6 * CES_4, data = training_set) 
summary(ols)


## IS AND OOS OLS

cat("IS R^2: ", 1 - ols$deviance/ols$null.deviance, ".\n", sep = "")

ols_dev <- function(outcomes, predictions){
  return(sum((outcomes - predictions)^2))
}

pred1 <- predict(ols,test_set,) 
ols_oos_dev <- ols_dev(test_set$ADAMSEMO_MEAN, pred1) 
pred_null <- mean(training_set$ADAMSEMO_MEAN) 
ols_null_dev <- ols_dev(test_set$ADAMSEMO_MEAN,pred_null)

cat("OOS R^2: ", 1 - ols_oos_dev /ols_null_dev, ".\n", sep = "")

## 5 Largest OLS coefficients

coefficients_ols <- coef(ols)[-1]
sorted_coefficients_ols <- sort(abs(coefficients_ols), decreasing = TRUE)
sorted_coefficients_ols[1:5]

percentage_change_64 <- exp(coef(ols, s = "lambda.min")["CES_45:CES_64"]) - 1
percentage_change_64
percentage_change_44 <- exp(coef(ols, s = "lambda.min")["CES_44"]) - 1
percentage_change_44
percentage_change_43 <- exp(coef(ols, s = "lambda.min")["CES_43"]) - 1
percentage_change_43
percentage_change_65 <- exp(coef(ols, s = "lambda.min")["CES_43:CES_65"]) - 1
percentage_change_65
percentage_change_62 <- exp(coef(ols, s = "lambda.min")["CES_44:CES_62"]) - 1
percentage_change_62



## lasso

lasso <- glmnetUtils::cv.glmnet(ADAMSEMO_MEAN ~ CES_1 + CES_2+ CES_3+ CES_4+ CES_5+ CES_6+ CES_7 + CES_6 * CES_4, data = training_set)
cv.lasso <- glmnetUtils::cv.glmnet(ADAMSEMO_MEAN ~ CES_1 + CES_2+ CES_3+ CES_4+ CES_5+ CES_6+ CES_7 + CES_6 * CES_4, data = training_set, nfold=5)
plot(cv.lasso)

cat("Lasso OOS R^2: ", 1 - cv.lasso$cvm[cv.lasso$index[1, 1]]/cv.lasso$cvm[1], ".\n", sep = "")
betahat <- coef(cv.lasso, s = "lambda.min")[-1, ]
betahat[1:5]


## ridge


cv.ridge <- glmnetUtils::cv.glmnet(ADAMSEMO_MEAN ~ CES_1 + CES_2+ CES_3+ CES_4+ CES_5+ CES_6+ CES_7 + CES_6 * CES_4, data = training_set,nfold=5, alpha=0)
plot(cv.ridge)
cat("Ridge OOS R^2: ", 1 - cv.ridge$cvm[cv.ridge$index[1, 1]]/cv.ridge$cvm[1], ".\n", sep = "")
betahat_ridge <- coef(cv.ridge, s = "lambda.min")[-1, ]
betahat_ridge[1:5]


## predictions

# observed
data[1, "ADAMSEMO_MEAN"] 

# lasso
preds_lasso <- predict(cv.lasso, training_set, s = "lambda.min")
preds_lasso[1, ]

# ridge
preds_ridge <- predict(cv.ridge, training_set, s = "lambda.min")
preds_ridge[1, ]

# ols 
preds_ols <- predict(ols, training_set)
preds_ols[1 ]



