
library(httr)
library(rvest)
library(pdftools)
library(tm)
library(urltools)


cat("\nFetching Supreme Court pages...\n")

years <- 18:25
base_url <- "https://www.supremecourt.gov/opinions/slipopinion/"

pdf_links <- c()

for (y in years) {
  
  url <- paste0(base_url, y)
  
  page <- read_html(GET(url, user_agent("Mozilla/5.0")))
  
  links <- page %>%
    html_nodes("a") %>%
    html_attr("href")
  
  # Keep only PDF links
  links <- links[grep("\\.pdf", links)]
  
  # Convert relative URLs properly
  links <- url_absolute(links, "https://www.supremecourt.gov")
  
  # Remove #page fragments
  links <- sub("#.*", "", links)
  
  pdf_links <- c(pdf_links, links)
}

# Remove duplicates
pdf_links <- unique(pdf_links)

cat("\nValid PDF links found:", length(pdf_links), "\n")




dir.create("pdfs", showWarnings = FALSE)

# Limit to avoid overload (assignment-friendly)
pdf_links <- pdf_links[1:10]

cat("\nDownloading PDFs...\n")


for (i in seq_along(pdf_links)) {

  tryCatch({

    res <- GET(pdf_links[i], user_agent("Mozilla/5.0"))

    if (status_code(res) == 200) {
      writeBin(content(res, "raw"),
               paste0("pdfs/doc_", i, ".pdf"))

      cat("Downloaded:", i, "\n")
    } else {
      cat("Skipped (status != 200):", i, "\n")
    }

  }, error = function(e) {
    cat("Failed:", i, "\n")
  })
}


cat("\nExtracting text from PDFs...\n")

files <- list.files("pdfs", full.names = TRUE)

texts <- lapply(files, pdf_text)

# Flatten list
texts <- unlist(texts)

cat("\nDocuments extracted:", length(texts), "\n")


corpus <- Corpus(VectorSource(texts))

cat("\nCorpus created.\n")


corpus <- tm_map(corpus, content_transformer(tolower))
corpus <- tm_map(corpus, removeNumbers)
corpus <- tm_map(corpus, removePunctuation)
corpus <- tm_map(corpus, removeWords, stopwords("english"))
corpus <- tm_map(corpus, stripWhitespace)

cat("\nCleaned Corpus:\n")
inspect(corpus)




tdm <- TermDocumentMatrix(corpus)
cat("\n--- POINT 1: TDM Inspection ---\n")
print(tdm)
# Optional: inspect(tdm[1:10, 1:5]) to show a small sample


cat("\n--- POINT 2: Frequent Terms (>= 100) ---\n")
freq_terms <- findFreqTerms(tdm, 100)
print(freq_terms)


m_freq <- as.matrix(tdm[freq_terms, ])
cat("\n--- POINT 3: Frequent Term Counts in Each Document ---\n")
print(m_freq)


row_sums_desc <- sort(rowSums(m_freq), decreasing = TRUE)
cat("\n--- POINT 3: Total Sums for Frequent Terms (Descending) ---\n")
print(row_sums_desc)


facebook_style_df <- data.frame(
  Document_ID = 1:ncol(tdm),
  File_Reference = paste0("Doc_", 1:ncol(tdm)),
  Total_Word_Count = colSums(as.matrix(tdm)),
  Unique_Word_Count = apply(as.matrix(tdm), 2, function(x) sum(x > 0)),
  Top_Term_Freq = apply(as.matrix(tdm), 2, max)
)

cat("\n--- POINT 4: Structured Data (Facebook-style columns) ---\n")
print(head(facebook_style_df, 11))
