library(tm)
library(SnowballC)
library(wordcloud)

text <- readLines("sample.txt")
cat("\nOriginal Text:\n")
print(text)

text <- tolower(text)
cat("\n\n\nLowercase Text:\n")
print(text)

corpus <- Corpus(VectorSource(text))
corpus <- tm_map(corpus, removeNumbers)
cat("\n\n\nNumberless Text:\n")
print(corpus)
# inspect(corpus)

cat("\n\n\nText without Stopwords:\n")
corpus <- tm_map(corpus, removeWords, stopwords("english"))
print(corpus)
# inspect(corpus)

cat("\n\n\nText without Punctuation:\n")
corpus <- tm_map(corpus, removePunctuation)
print(corpus)
# inspect(corpus)

cat("\n\n\nText without Whitespace:\n")
corpus <- tm_map(corpus, stripWhitespace)
print(corpus)
# inspect(corpus)

cat("\n\n\nStemmed Text:\n")
corpus <- tm_map(corpus, stemDocument)
print(corpus)
# inspect(corpus)
 
cat("\n\n\nText without chosen words:\n")
corpus <- tm_map(corpus, removeWords, c("data", "trump"))
print(corpus)
# inspect(corpus)
 
cat("\n\n\nDocument Term Matrix(DTM):\n")
dtm <- DocumentTermMatrix(corpus)
print(dtm)

cat("\n\n\nDTM to Normal Matrix: \n")
mat <- as.matrix(dtm)
print(mat)

cat("\n\n\nColumn Sums of matrix in decreasing order:\n")
freq <- colSums(mat)
freq <- sort(freq, decreasing = TRUE)
print(freq)


cat("\n\n\nDataframe using colSums as words and rowSums as frequence:\n")
df <- data.frame(
   Words = names(freq),
  Frequency = freq
)
print(df)


png("wordcloud.png")
wordcloud(df$Words, df$Frequency, main="Word Cloud")
dev.off()
cat("\n\n\nWordcloud Generated Successfully\n")

