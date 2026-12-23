income_data <- read.table(
  "zipIncome.txt",
  sep = "|",
  header = TRUE,
  fill = TRUE,
  stringsAsFactors = FALSE
)
#help(read.table)

names(income_data) <- c("zipCode", "income")

# Remove rows with missing values
income_data <- na.omit(income_data)
income_data$zipCode <- as.integer(income_data$zipCode)

#a
summary(income_data)

avg_income <- mean(income_data$income)
med_income <- median(income_data$income)

cat("Mean income:", round(avg_income, 2), "\n")
cat("Median income:", round(med_income, 2), "\n")

#b
plot(
  income_data$zipCode,
  income_data$income,
  main = "Household Income across ZIP Codes",
  xlab = "ZIP Code Prefix",
  ylab = "Mean Household Income ($)",
  col = "steelblue",
  pch = 18,
  cex = 1.5
)

outliers <- subset(
  income_data,
  income <= 7000 | income >= 200000
)

print(outliers)

clean_data <- subset(
  income_data,
  income > 7000 & income < 200000
)

#c
new_mean <- mean(clean_data$income)
cat("Filtered mean income:", round(new_mean, 2), "\n")

#d
boxplot(
  income ~ zipCode,
  data = clean_data,
  main = "Household Income Distribution",
  xlab = "Income Data",
  ylab = "Income ($)",
  col = "lightblue",
  border = "darkblue"
)

#e
boxplot(
  income ~ zipCode,
  data = clean_data,
  clean_data$income,
  log = "y",
  main = "Household Income on Log Scale",
  xlab = "Income Data",
  ylab = "Income ($, log scale)",
  col = "lightgreen"
)

library(ggplot2)

clean_data$zipCode <- as.factor(clean_data$zipCode)

#f
plot1 <- ggplot(
  clean_data,
  aes(x = zipCode, y = income)
) +
  geom_point(
    position = "jitter",
    alpha = 0.2,
    size = 1,
    color = "steelblue"
  ) +
  scale_y_log10() +
  labs(
    title = "Income Levels by ZIP Code",
    x = "ZIP Code Prefix",
    y = "Household Income ($, log10)"
  ) +
  theme_minimal()

print(plot1)

#g
plot2 <- ggplot(
  clean_data,
  aes(x = zipCode, y = income)
) +
  geom_point(
    aes(color = zipCode),
    position = "jitter",
    alpha = 0.2,
    size = 1
  ) +
  geom_boxplot(
    fill = NA,
    outlier.shape = NA,
    color = "black",
    linewidth = 1.2 
  ) +
  scale_y_log10() +
  labs(
    title = "Comparison of Income Distributions by ZIP Code",
    x = "ZIP Code Prefix",
    y = "Household Income ($, log10)",
    color = "ZIP Code"
  ) +
  theme_minimal()

print(plot2)
