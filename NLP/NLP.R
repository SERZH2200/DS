#4.8
#TF-IDF - повышает оценку термина, который часто встречается в текущем документе и при этом встречается редко в остальных жокументах
#4.9
#Снижение размерности понижает объем вычислений и повышает качество модели, достигается путем отбрасывания окончаний, суффиксов, приставок,
#выброс артиклйей, местоимений

#4.10
# Собрать данные, очистить от спама, дубликатов, уменьшить размерность, определить тональность отзывов
# Преимущества - можно быстро заметить всплеск жалоб, повторяющиеся жалобы помогают понять, что менять в первую очередь
# Проблемы - могут быть саркастические комментарии, что затруднит анализ текста; Как правильно структурировать неструктурированные данные
#4.11
review <- paste(
  "Sneaky Fees!",
  "Do you carefully read every word on your statement and every notice your bank every sent you?",
  "If you've missed one, Yoyodyne Bank is NOT the bank for you!",
  "Close all your accounts especially if you're going overseas!!"
)

#официальный список Snowball, очистка комментариев после |
stop_url <- "https://snowballstem.org/algorithms/english/stop.txt"
stop_lines <- readLines(stop_url, encoding = "UTF-8")
stop_words <- trimws(sub("\\|.*$", "", stop_lines))
stop_words <- stop_words[nzchar(stop_words)]

#сохраняется апостроф внутри сокращений
review <- tolower(review)
matches <- gregexpr("[a-z]+('[a-z]+)?", review, perl = TRUE)
words <- regmatches(review, matches)[[1]]#вектор слов из ревью, состоящих из латинских букв, включая апострофы

#слова, которых нет в списке стоп-слов
kept_words <- words[!(words %in% stop_words)]

bow_a <- sort(table(kept_words), decreasing = TRUE)
print(bow_a)#Мешок слов

stems <- SnowballC::wordStem(kept_words, language = "english")

bow_b <- sort(table(stems), decreasing = TRUE)#Обрезаются окончания
print(bow_b)

library(tm)
library(wordcloud)

data("crude")

#4.12b
tokenize_raw <- function(x) {
  text <- paste(as.character(x), collapse = " ")
  strsplit(trimws(text), "[[:space:]]+")[[1]]
}

dtm <- DocumentTermMatrix(#Матрица вида документ*термин, здесь документ 1 -> 1 строка
  crude[2],
  control = list(
    tokenize = tokenize_raw,
    tolower = TRUE,
    wordLengths = c(1, Inf),
    weighting = weightTf
  )
)

counts <- as.matrix(dtm)[1, ]
top20 <- head(counts[order(-counts, names(counts), method = "radix")], 20)
print(top20)

set.seed(42)
wordcloud(
  words = names(top20),
  freq = as.numeric(top20),
  min.freq = 1,
  random.order = FALSE,
  rot.per = 0,
  scale = c(3, 0.8),
  colors = c("#476780", "#265F79", "#04636B", "#183B52")
)

#c

tokenize_clean <- function(x) {
  text <- gsub("[[:punct:][:digit:]]+", " ", as.character(x))
  tokenize_raw(text)
}

dtm_clean <- DocumentTermMatrix(
  crude[2],
  control = list(
    tokenize = tokenize_clean,
    tolower = TRUE,
    stopwords = stopwords("en"),
    wordLengths = c(2, Inf),
    weighting = weightTf
  )
)

counts_clean <- as.matrix(dtm_clean)[1, ]
top20_clean <- head(
  counts_clean[order(-counts_clean, names(counts_clean), method = "radix")],
  20
)
print(top20_clean)
set.seed(42)
wordcloud(
  words = names(top20_clean),
  freq = as.numeric(top20_clean),
  min.freq = 1,
  random.order = FALSE,
  rot.per = 0,
  scale = c(3, 0.8),
  colors = c("#476780", "#265F79", "#04636B", "#183B52")
)
 
#d
dtm_raw_all <- DocumentTermMatrix(
  crude,
  control = list(
    tokenize = tokenize_raw,
    tolower = TRUE,
    wordLengths = c(1, Inf),
    weighting = weightTf
  )
)

#e
dtm_clean_all <- DocumentTermMatrix(
  crude,
  control = list(
    tokenize = tokenize_clean,
    tolower = TRUE,
    stopwords = stopwords("en"),
    wordLengths = c(2, Inf),
    weighting = weightTf
  )
)

get_top_tfidf <- function(dtm) {
  weighted_dtm <- weightTfIdf(dtm, normalize = TRUE)#замена tf на tfidf
  scores <- as.matrix(weighted_dtm)[2, ]
  scores <- scores[scores > 0]
  
  head(scores[order(-scores, names(scores), method = "radix")], 20)
}

top20_d <- get_top_tfidf(dtm_raw_all)
top20_e <- get_top_tfidf(dtm_clean_all)

print(top20_d)
print(top20_e)

plot_tfidf_cloud <- function(scores) {
  set.seed(42)
  wordcloud(
    words = names(scores),
    freq = as.numeric(scores),
    min.freq = 0,
    random.order = FALSE,
    rot.per = 0,
    scale = c(3, 0.8),
    colors = c("#476780", "#265F79", "#04636B", "#183B52")
  )
}

plot_tfidf_cloud(top20_d)#d
plot_tfidf_cloud(top20_e)#e
