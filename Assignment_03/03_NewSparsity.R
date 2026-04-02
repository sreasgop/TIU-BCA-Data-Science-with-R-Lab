library(httr)
library(rvest)
library(pdftools)
library(tm)
library(SnowballC)


url <- "https://policy.unt.edu/policy/04-008"
response <- GET(url, user_agent("Mozilla/5.0"))
page <- read_html(response)
cat("\nWebpage fetched successfully.\n")


links <- page %>% html_nodes("a") %>% html_attr("href")
pdf_links <- links[grep("\\.pdf", links)]
pdf_link <- paste0("https://policy.unt.edu", pdf_links[1])
cat("\nPDF Link Found:\n", pdf_link, "\n")
download.file(pdf_link, "policy.pdf", mode = "wb")


raw_text_vector <- pdf_text("policy.pdf")
start_page <- grep("Policy Responsibilities", raw_text_vector)[1]
target_text <- raw_text_vector[start_page:length(raw_text_vector)]


corpus <- Corpus(VectorSource(target_text))
corpus <- tm_map(corpus, content_transformer(tolower))
corpus <- tm_map(corpus, removeNumbers)
corpus <- tm_map(corpus, removePunctuation)
corpus <- tm_map(corpus, removeWords, stopwords("english"))
corpus <- tm_map(corpus, stripWhitespace)
corpus <- tm_map(corpus, stemDocument)

cat("\nCleaned Corpus Sample (Page 1):\n")
inspect(corpus[1])


dtm <- DocumentTermMatrix(corpus)
cat("\nInitial DTM Status:\n")
print(dtm)


freq <- colSums(as.matrix(dtm))
freq <- sort(freq, decreasing = TRUE)
cat("\nTop 20 Words:\n")
print(head(freq, 20))

cat("\nTerms with frequency >= 5:\n")
print(findFreqTerms(dtm, 5))

# --- Iterative Sparsity Reduction ---
# The goal is 5% sparsity (0.05). 
# We start with a high threshold and lower it until we hit the target.
current_sparsity <- 1 # Start at 100%
threshold <- 0.99
dtm_final <- dtm

cat("\nStarting Sparsity Reduction Loop...\n")

while(current_sparsity > 0.05 && threshold > 0.01) {
  dtm_temp <- removeSparseTerms(dtm, threshold)
  
  # Calculate current sparsity: (Number of zeros) / (Total cells)
  n_zeros <- sum(as.matrix(dtm_temp) == 0)
  total_cells <- prod(dim(dtm_temp))
  current_sparsity <- n_zeros / total_cells
  
  dtm_final <- dtm_temp
  
  cat(sprintf("Threshold: %.2f | Current Sparsity: %.2f%%\n", 
              threshold, current_sparsity * 100))
  
  # Gently lower the threshold to find the 5% sweet spot
  threshold <- threshold - 0.05 
}

cat("\nFinal DTM after achieving target sparsity:\n")
print(dtm_final)


final_freq <- colSums(as.matrix(dtm_final))
cat("\nCommon terms in the 5% sparse matrix:\n")
print(names(sort(final_freq, decreasing = TRUE)))