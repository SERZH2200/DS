# Create training data
data = read.csv("/home/serzh112263/Загрузки/survey.csv")
data$price20 = as.numeric(data$Price == 20)
data$price30 = as.numeric(data$Price == 30)
data = subset(data, select = -c(Price))
head(data, 5)

# a
logisModel <- glm(MYDEPV ~ Income + Age + price20 + price30, data = data, family = binomial)
summary(logisModel)
logisModel$coefficients

# b
exp(logisModel$coefficients[2])
(exp(logisModel$coefficients[2])) * 100 - 100

# c
exp(logisModel$coefficients[5])
100 - (exp(logisModel$coefficients[5])) * 100

# predictions
data$odds_ratio <- exp(predict(logisModel, type = "link"))
data$prediction <- data$odds_ratio / (1 + data$odds_ratio)
head(data, 10)

# d
Sum_Mydepv = sum(data$MYDEPV)
Sum_Mydepv
Sum_Prob = sum(data$Prob)
Sum_Prob

# e
x <- data.frame(Income = 58, Age = 25, price20 = 1, price30 = 0)
p <- predict(logisModel, x, type = "response")
p
