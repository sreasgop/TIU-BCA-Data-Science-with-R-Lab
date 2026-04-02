library(tm)
library(wordcloud)
library(syuzhet)

file <- file.choose()

text <- readLines(file)

corpus <- Corpus(VectorSource(text))

corpus <- tm_map(corpus, content_transformer(function(x)
  gsub("[@#!/—]", " ", x)))

corpus <- tm_map(corpus, removeNumbers)
corpus <- tm_map(corpus, removeWords, stopwords("english"))

corpus <- tm_map(corpus, stripWhitespace)
corpus <- tm_map(corpus, content_transformer(tolower))

corpus <- tm_map(corpus, removeWords,
                 c("company","manager","assistant"))
corpus <- tm_map(corpus, removePunctuation)

dtm <- DocumentTermMatrix(corpus)
mat <- as.matrix(dtm)

freq <- colSums(mat)
freq <- sort(freq, decreasing = TRUE)

cat("\nTop 5 Words:\n")
print(head(freq,5))

barplot(head(freq,5), col="blue",
        main="Top 5 Words")

png("PopularWords.png", width = 800, height = 800)
wordcloud(names(freq), freq, min.freq = 5, main = "Word Cloud")
dev.off()

sentiment <- get_sentiment(text)
cat("\nSentiment:\n")
print(sentiment)


emotion <- get_nrc_sentiment(text)
cat("\n\nEmotion:\n")
print(head(emotion))
