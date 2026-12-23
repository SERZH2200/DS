library(e1071)
data <- read.csv("/home/serzh112263/RLabs/NB/nbtrain.csv")
data_train <- head(data, 9010)
data_test <- tail(data, 1000)
class(data_train$income)
class(data_train$educ)
#4.5a
data_train$income <- factor(data_train$income)
income_model <- naiveBayes(income ~ age + sex + educ, data = data_train)
print(prop.table(income_model$apriori))
print(income_model$tables)#Распределение признаков внутри классов

income_pred <- predict(income_model, newdata = data_test, type = "class")#применение уже обученной модели к тестовым данным
#type = "class" - вернуть в переменную самый вероятный класс
income_actual <- factor(data_test$income, levels = levels(data_train$income))
#print(income_actual)
income_matrix <- table(Prediction = income_pred, Actual = income_actual)#матрица ошибок
print(income_matrix)

overall_error <- 1 - sum(diag(income_matrix)) / sum(income_matrix)#общая доля ошибок
class_errors <- 1 - diag(income_matrix) / colSums(income_matrix)
#считаем долю ошибок каждого класса, в нашем случае 1-787/793, 1-0/132, 1-8/75

print(round(100 * c(Overall = overall_error, class_errors), 2))#вывод в процентах

#4.6a
data_train <- head(data, 9010)
data_test <- tail(data, 1000)
data_train$sex <- factor(data_train$sex)
sex_model <- naiveBayes(sex ~ age + educ + income, data = data_train)

sex_pred <- predict(sex_model, newdata = data_test, type = "class")
sex_actual <- factor(data_test$sex, levels = levels(data_train$sex))

sex_matrix <- table(Prediction = sex_pred, Actual = sex_actual)
print(sex_matrix)

overall_error <- 1 - sum(diag(sex_matrix)) / sum(sex_matrix)
class_errors <- 1 - diag(sex_matrix) / colSums(sex_matrix)

print(round(100 * c(Overall = overall_error, class_errors), 2))

#4.6b
female_rows <- which(data_train$sex == "F")
male_rows   <- which(data_train$sex == "M")

selected_rows <- c(sample(female_rows, size = 3500, replace = FALSE), sample(male_rows, size = 3500, replace = FALSE))
balanced_train <- data_train[selected_rows, ]

balanced_model <- naiveBayes(sex ~ age + educ + income,data = balanced_train)
print(prop.table(balanced_model$apriori))
print(balanced_model$tables)

balanced_pred <- predict(balanced_model, newdata = data_test, type = "class")

balanced_matrix <- table(Prediction = balanced_pred, Actual = sex_actual)
print(balanced_matrix)

balanced_accuracy <- sum(diag(balanced_matrix)) / sum(balanced_matrix)
balanced_errors <- 1 - diag(balanced_matrix) / colSums(balanced_matrix)

print(round(100 * c(Accuracy = balanced_accuracy, balanced_errors), 2))

results <- matrix(NA_real_, nrow = 4, ncol = 3)#заполняется пропущенными даблами
colnames(results) <- c("Accuracy", "Error_F", "Error_M")

for (i in seq_len(4)) {
  selected_rows <- c(
    sample(female_rows, size = 3500, replace = FALSE),
    sample(male_rows,   size = 3500, replace = FALSE)
  )
  balanced_train <- data_train[selected_rows, ]
  
  repeat_model <- naiveBayes(
    sex ~ age + educ + income,
    data = balanced_train
  )
  
  #Проверяем очередную модель на исходных 1000 тестовых записях
  repeat_pred <- predict(repeat_model, newdata = data_test, type = "class")
  if (i == 1) {
    first_rows <- selected_rows
    first_pred <- repeat_pred
  } else {
    cat(
      "Повтор", i,
      "| новых строк относительно первого повтора:",
      length(setdiff(selected_rows, first_rows)),
      "| изменившихся прогнозов:",
      sum(repeat_pred != first_pred),
      "\n"
    )
  }
  repeat_matrix <- table(Prediction = repeat_pred, Actual = sex_actual)
  
  # Считаем точность и ошибки для F и M
  accuracy <- sum(diag(repeat_matrix)) / sum(repeat_matrix)
  errors <- 1 - diag(repeat_matrix) / colSums(repeat_matrix)
  
  # Записываем метрики в процентах в i-ю строку
  results[i, ] <- 100 * c(accuracy, errors["F"], errors["M"])
}

print(round(results, 2))
