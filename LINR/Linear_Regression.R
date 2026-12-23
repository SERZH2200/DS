library(ggplot2)

csv_file <- "~/RLabs/LINR/zeta.csv"
zeta <- read.csv(csv_file, row.names = 1)#Первый столбец становится именами строк
zeta <- subset(zeta, sex == "F", select = -c(zcta, sex))#должен быть чисто женский датасет

zeta <- subset(#очистка датасета по условию
  zeta,
  meaneducation > 8 & meaneducation < 18 &
    meanhouseholdincome > 10000 & meanhouseholdincome < 200000 &
    meanemployment > 0 & meanemployment < 3 &
    meanage > 20 & meanage < 60
)

zeta$log_income <- log10(zeta$meanhouseholdincome)#добавляем столбец с логарифмом дохода
#переименовываем по условию
names(zeta)[names(zeta) == "meanage"] <- "age"
names(zeta)[names(zeta) == "meaneducation"] <- "education"
names(zeta)[names(zeta) == "meanemployment"] <- "employment"

hist(zeta$meanhouseholdincome,#распределение похоже на нормальное -> датасет хорош для ЛинР по ЮП
     breaks = 30,
     col = "steelblue",
     border = "white",
     main = "Распределение meanhouseholdincome",
     xlab = "meanhouseholdincome",
     ylab = "Частота")

# a. Диаграмма рассеяния и корреляция с возрастом
print(
  ggplot(zeta, aes(age, log_income)) +
    geom_point(alpha = 0.2) +
    labs(x = "Mean age", y = "log10(Mean household income)")
)
print(c(correlation_age = cor(zeta$age, zeta$log_income)))#Получаем отрицательную корреляцию возраста и дохода

# b.t-критерий
model_age <- lm(log_income ~ age, data = zeta)
summary_age <- summary(model_age)
alpha <- 0.05
critical_t <- qt(1 - alpha / 2, df.residual(model_age))
print(coef(summary_age)["age", ])
print(list(
  critical_abs_t = critical_t,
  age_significant = abs(coef(summary_age)["age", "t value"]) > critical_t
))

# c. R²
sst <- sum((zeta$log_income - mean(zeta$log_income))^2)
sse <- sum(residuals(model_age)^2)
print(c(r_squared_age = 1 - sse / sst))

# d. F-критерий для модели по возрасту
print(anova(model_age))
f_stat <- summary_age$fstatistic
critical_f <- qf(1 - alpha, f_stat[["numdf"]], f_stat[["dendf"]])
print(c(critical_f = critical_f))

# e. Подробная сводка модели по возрасту
print(summary_age)

# f. Диаграмма рассеяния и корреляция с образованием
print(# диаграмма рассеяния уже по образованию
  ggplot(zeta, aes(education, log_income)) +
    geom_point(alpha = 0.2) +
    labs(x = "Mean education", y = "log10(Mean household income)")
)
print(c(correlation_education = cor(zeta$education, zeta$log_income)))#положительная корреляция

# g. Регрессия по образованию и сравнение моделей
model_education <- lm(log_income ~ education, data = zeta)
summary_education <- summary(model_education)
print(summary_education)
print(c(# r^2 у модели по образования сильно луччше значит модель сильнее
  r_squared_age = summary_age$r.squared,
  r_squared_education = summary_education$r.squared
))

# h. Множественная линейная регрессия
model_multiple <- lm(log_income ~ age + education + employment, data = zeta)
print(summary(model_multiple))#Если добавить ещё признаки, то модель усиливается,
#R^2 растёт, а p-value у всех признаков <<<<0.05

# i. Изменение дохода в процентах на единицу образования
education_coef <- coef(model_multiple)[["education"]]
print(c(income_change_pct = 100 * (10^education_coef - 1)))

# j. Фактические и прогнозные значения на обучающей выборке
predictions <- data.frame(
  actual_log_income = zeta$log_income,#фактические значения
  predicted_log_income = fitted(model_multiple)#прогнозы
)

print(
  ggplot(predictions, aes(actual_log_income, predicted_log_income)) +
    geom_point(alpha = 0.2) +
    geom_abline(intercept = 0, slope = 1, color = "red") +
    coord_equal() +
    labs(x = "Actual log10(income)", y = "Predicted log10(income)")
)
#когда фактический доход низкий, прогноз завышает, когда высокий, наоборот занижает
#получается что диапазон прогнозируемых уже фактических

# k. Ошибки прогноза по диапазонам фактического дохода
income_range <- cut(
  zeta$meanhouseholdincome,
  breaks = c(10000, 25000, 50000, 75000, 100000, 150000, 200000),
  labels = c("10-25k", "25-50k", "50-75k", "75-100k", "100-150k", "150-200k"),
  right = FALSE
)

predicted_income <- 10^predictions$predicted_log_income
prediction_error_pct <- 100 * (predicted_income / zeta$meanhouseholdincome - 1)
errors_by_range <- split(prediction_error_pct, income_range, drop = TRUE)

income_errors <- do.call(rbind, lapply(errors_by_range, function(errors) {
  data.frame(
    n = length(errors),#число элементов в группе
    median_error_pct = median(errors),#медиана со знаком
    mean_abs_error_pct = mean(abs(errors))#сколько процентов в среднем отклонился прогноз от факта
  )
}))
print(round(income_errors, 2))#по выводу также видно, что при маленьких доходах завышается, при высоких, занижается

