data <- read.csv("/home/serzh112263/Загрузки/survey.csv")
data_train <- head(data, 600)
data_test <- tail(data, 150)

#a
library(rpart)
library(rpart.plot)

decision_tree <- rpart(
  as.factor(MYDEPV) ~ Price + Income + Age,
  data = data_train,
  method = "class",
  parms = list(split = "information"),
  control = rpart.control(xval = 3)
)
printcp(decision_tree)
rpart.plot(decision_tree, extra = 106)

#b

# Прогнозы дерева и фактические классы на обучающей выборке
pred <- predict(decision_tree, newdata = data_train, type = "class")
actual <- factor(data_train$MYDEPV, levels = levels(pred))

# Строки — прогноз, столбцы — фактический класс
error_matrix <- table(Prediction = pred, Actual = actual)
print(error_matrix)
#какой класс лучше распознается на обучающей выборке
print(26 / (26 + 314))
print(19 / (19 + 241))

#c - общая доля ошибки
print((19 + 26) / (19 + 26 + 314 + 241))

#d
library(ROCR)

pred <- prediction(predict(decision_tree, type = "prob")[, 2], data_train$MYDEPV)
roc <- performance(pred, "tpr", "fpr")
plot(roc, col = "blue", main = "ROC Analysis, using library ROCR")
lines(x = c(0, 1), y = c(0, 1), col = "red", lwd = 2)#lwd - толшниа линии
auc <- performance(pred, "auc")
print(auc@y.values)

#e
pred <- predict(decision_tree, newdata = data_test, type = "class")
actual <- factor(data_test$MYDEPV, levels = levels(pred))

# Строки — прогноз, столбцы — фактический класс
error_matrix <- table(Prediction = pred, Actual = actual)
print(error_matrix)
print(10 / (10 + 76))
print(6 / (6 + 58))

prob_test <- predict(decision_tree, newdata = data_test, type = "prob")[, "1"]
pred_roc <- prediction(prob_test, data_test$MYDEPV, label.ordering = c("0", "1"))
roc <- performance(pred_roc, "tpr", "fpr")
plot(roc, col = "blue", lwd = 2, main = "ROC-кривая на тестовой выборке")
abline(a = 0, b = 1, col = "red", lty = 2)
auc <- performance(pred_roc, "auc")
print(auc@y.values[[1]])

#f
gini_tree <- rpart(
  as.factor(MYDEPV) ~ Price + Income + Age,
  data = data_train,
  method = "class",
  parms = list(split = "gini"),
  control = rpart.control(xval = 3)
)
printcp(gini_tree)
rpart.plot(gini_tree, extra = 106)

pred <- predict(gini_tree, newdata = data_train, type = "class")
actual <- factor(data_train$MYDEPV, levels = levels(pred))

# Строки — прогноз, столбцы — фактический класс
error_matrix <- table(Prediction = pred, Actual = actual)
print(error_matrix)

print(26 / (26 + 314))
print(19 / (19 + 241))

pred <- prediction(predict(gini_tree, type = "prob")[, 2], data_train$MYDEPV)
roc <- performance(pred, "tpr", "fpr")
plot(roc, col = "blue", main = "ROC Analysis, using library ROCR")
lines(x = c(0, 1), y = c(0, 1), col = "red", lwd = 2)#lwd - толшниа линии
auc <- performance(pred, "auc")
print(auc@y.values)
#gini и энтропия дали абсолютно одинаковые деревья и матрицы ошибок и AUC  соответственно такой же
#g
cp_table <- gini_tree$cptable
best_cp <- cp_table[which.min(cp_table[, "xerror"]), "CP"]
pruned <- prune(gini_tree, best_cp)
printcp(pruned)
rpart.plot(pruned, extra = 106)

#h
pred_pruned <- predict(pruned, newdata = data_train, type = "class")
actual_pruned <- factor(data_train$MYDEPV, levels = levels(pred_pruned))

# Строки — прогноз, столбцы — фактический класс
matrix_pruned <- table(Prediction = pred_pruned, Actual = actual_pruned)
print(matrix_pruned)
print(43 / (43 + 217))
print(18 / (18+322))
print((43 + 18) / 600)

pred <- prediction(predict(pruned, type = "prob")[, 2], data_train$MYDEPV)
roc <- performance(pred, "tpr", "fpr")
plot(roc, col = "blue", main = "ROC Analysis, using library ROCR")
lines(x = c(0, 1), y = c(0, 1), col = "red", lwd = 2)#lwd - толшниа линии
auc <- performance(pred, "auc")
print(auc@y.values)
