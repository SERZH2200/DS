library(arules)
library(arulesViz)
#library(ggplot2)
txn <- read.transactions("/home/serzh112263/RLabs/AR/AssociationRules.csv",
                         format = "basket", sep = " ")

itemFrequencyPlot(txn,topN = 10, cex.names = 0.8)#как часто каждый товар встречается в корзинах
tab <- itemFrequency(txn)#вектор в котором хранятся айтемы и их частоты появления
sort(tab, decreasing = TRUE)

# a 
tail(sort(tab), 1)

# b
max(size(txn))#size(txn) - вектор количеств разных товар в транзакциях

# c
rules <- apriori(txn, parameter = list(support = 0.01, confidence = 0),
                control = list(verbose = TRUE))
length(rules)

# d
rules50 <- apriori(txn, parameter = list(support = 0.01, confidence = 0.5),
                  control = list(verbose = FALSE))
length(rules50)

# e
c(confidence_0 = length(rules), confidence_50 = length(rules50))

# f
plot(rules, measure = c("support", "confidence"), shading = "lift", jitter = 0)

# g, h, i
plot(rules, measure = c("support", "lift"), shading = "confidence", jitter = 0)
#строки правила столбцы метрики
rule_points <- quality(rules)
rule_points$rule <- labels(rules)

plot_f <- plotly::plot_ly(
  rule_points, x = ~support, y = ~confidence, z = ~lift,
  type = "scatter3d", mode = "markers", marker = list(size = 2),
  text = ~rule, hoverinfo = "text+x+y+z"
)
print(plot_f)

# g, h, i
plot_ghi <- plotly::plot_ly(
  rule_points, x = ~support, y = ~lift, z = ~confidence,
  type = "scatter3d", mode = "markers", marker = list(size = 2),
  text = ~rule, hoverinfo = "text+x+y+z"
)
print(plot_ghi)

# j
rules1 <- apriori(txn, parameter = list(support = 0.1, confidence = 0),
                 control = list(verbose = FALSE))
plot(rules1, engine = "htmlwidget", measure = c("support", "lift"),
     shading = "confidence", jitter = 0)

coincidental <- subset(rules1,
                      lhs %in% c("item16", "item10", "item92") &
                      rhs %in% "item13")
coincidental <- coincidental[size(lhs(coincidental)) == 1]#выбираем с одним айтемом слева правила
inspect(coincidental)#выводит три правила в консоль

subrules <- subset(rules, confidence > 0.8)#отбор правил с confidence > 0.8
inspect(subrules)#вывод всех таких правил

# k
a <- sort(subrules, by = "lift", decreasing = TRUE)
inspect(a)
inspect(tail(a, 10))

# n
subrules2 <- head(sort(rules, by = "lift", decreasing = TRUE), 3)
inspect(subrules2)

# o
set.seed(42)
graph_plot <- plot(
  subrules2, method = "graph", engine = "ggplot2", layout = "kk",
  control = list(
    edges = ggraph::geom_edge_link(
      colour = "grey35", linewidth = 0.8,
      start_cap = ggraph::circle(4, "mm"), end_cap = ggraph::circle(4, "mm"),
      arrow = grid::arrow(length = grid::unit(3, "mm"), type = "closed")
    ),
    nodes = ggraph::geom_node_point(
      ggplot2::aes(filter = type == 2, colour = lift), size = 7
    ),
    nodetext = ggraph::geom_node_label(
      ggplot2::aes(filter = type == 1, label = label),
      repel = TRUE, size = 4, colour = "black", fill = "white"
    )
  )
) + ggplot2::scale_colour_gradient(low = "#FDB863", high = "#B2182B")
print(graph_plot)

# p
rule_stats <- data.frame(
  order = size(rules),
  support = quality(rules)$support
)

boxplot(support ~ order, data = rule_stats, xlab = "Число товаров в правиле", ylab = "Support")
aggregate(support ~ order, data = rule_stats, FUN = median)

# q, r
train_set <- head(txn, 8000)
test_set <- tail(txn, 2000)

rules_train <- apriori(train_set,
                      parameter = list(support = 0.01, confidence = 0.8),
                      control = list(verbose = FALSE))
inspect(rules_train)

rules_test <- apriori(test_set,
                     parameter = list(support = 0.01, confidence = 0.8),
                     control = list(verbose = FALSE))
inspect(rules_test)

common_rules <- intersect(labels(rules_train), labels(rules_test))
c(train = length(rules_train), test = length(rules_test),
  common = length(common_rules))

test_quality <- interestMeasure(rules_train,
                               measure = c("support", "confidence", "lift", "count"),
                               transactions = test_set, reuse = FALSE)
data.frame(rule = labels(rules_train),
           support_train = quality(rules_train)$support,
           support_test = test_quality$support,
           confidence_train = quality(rules_train)$confidence,
           confidence_test = test_quality$confidence,
           lift_train = quality(rules_train)$lift,
           lift_test = test_quality$lift)

