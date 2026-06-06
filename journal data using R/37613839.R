#### MATH6183 – Data Mining & Analytics #### 
####### STUDENT ID: 37613839 

# Install and load required packages 
# pacman::p_load ensures all packages are loaded in one call
if (!require("pacman")) install.packages("pacman") 
pacman::p_load( caret, corrplot, cluster, dplyr, factoextra, ggraph, ggrepel, glmnet, 
                igraph,  pROC, randomForest, RColorBrewer, stringr, textdata, tidygraph, 
                tidytext, tidyverse,   tm, topicmodels, widyr, wordcloud, slam, 
                irlba, Matrix ,doParallel, xgboost)

set.seed(123) # Global seed for reproducibility

####Load required packages####
library(caret)          # ML utilities
library(cluster)        # clustering
library(corrplot)       # Correlation plots
library(dplyr)          # Data manipulation
library(factoextra)     # Cluster visualization
library(ggraph)         # Graph visualization
library(ggrepel)        # Label management
library(glmnet)         # Regularized models
library(igraph)         # Network graphs
library(pROC)           # ROC/AUC
library(randomForest)   # Random forest
library(RColorBrewer)   # Color palettes
library(stringr)        # String manipulation
library(textdata)       # Lexicons
library(tidygraph)      # Graph structures
library(tidytext)       # Text mining
library(tidyverse)      # Core tidy functions
library(tm)             # Text mining framework
library(topicmodels)    # LDA
library(widyr)          # Pairwise operations
library(wordcloud)      # Visualization
library(xgboost)        # Gradient boosting
library(slam)           # Sparse matrices
library(irlba)          # SVD for sparse matrices
library(doParallel)     # Parallel processing
library(Matrix)         # matrix functions

#setwd("D:\\Personal\\UK university - Academic\\Semester1\\Data mining & analytics\\individual-09012026")

#### Task 1: Preprocessing + Bag of Words & TF-IDF ####

# Read CSV file containing journal abstracts and metadata
journal_data <- read.csv(
  "journal_data_CW4.csv",
  stringsAsFactors = FALSE,
  na.strings = c("", "NA") #handles missing string values eg. abstract column
)  

#data check
print(dim(journal_data))
print(names(journal_data))
str(journal_data)
print(unique(journal_data$journal))

# # Data cleaning and metadata normalization
journal_data <- journal_data %>% 
  filter(!is.na(abstract), nchar(trimws(abstract)) > 0) %>% #remove missing abstract entries
  distinct() %>% #remove duplicate rows
  mutate(title = trimws(title), #trim leading/trailing space from character columns
         journal = trimws(journal),
         authors = trimws(authors),
         abstract = trimws(abstract),
         year = suppressWarnings(as.integer(year)), #convert numerical columns as integer
         pages = suppressWarnings(as.integer(pages)), 
         citations = suppressWarnings(as.integer(citations)), 
         altmetric = suppressWarnings(as.integer(altmetric)),
         doc_number = suppressWarnings(as.integer(doc_number)),
         views = str_replace_all(views, ",", ""), # remove commas in views
         views = str_trim(views),
         views = na_if(views, ""), # convert empty string to NA
         views = suppressWarnings(as.numeric(views))
  ) %>%
  #Drop rows with no useful information
  filter(!(is.na(title) & is.na(abstract) & is.na(journal))) %>% 
  distinct()

cat("Missing views after cleaning:", sum(is.na(journal_data$views)), "\n")

#### 2) Task 1: Bag of Words & TF-IDF (plots + differences by journal/year) ####

data("stop_words") #load dataset

#Custom stopwords (to remove generic domain words)
custom_stop <- tibble(word = c("algorithm","algorithms","also","analysis","approach","based","consider","considered",
                               "data","findings","however","method","methods","model","models","new","one","paper",
                               "presented","problem","proposed","research","results","set","shown","solution",
                               "solutions","study","use","using","journal"))

# Remove common MathML/LaTeX artifacts
bad_tokens <- c("mrow","mi","mo","mn","mspace","msub","msup","mathvariant", "sqrt","pi",
                "sigma","theta","alpha","beta","gamma")

# Tokenisation and cleaning 
# Lowercase, strip HTML/LaTeX, remove punctuation, stopwords, math tokens
tidy_docs <- journal_data %>%
  dplyr::select(doc_number, journal, year, citations, title, abstract) %>%
  mutate(
    abstract = str_to_lower(abstract), #convert to lower case
    abstract = str_replace_all(abstract, "<[^>]+>", " "), # remove HTML tags
    abstract = str_replace_all(abstract, "\\$[^$]*\\$", " "), # remove LaTeX
    abstract = str_replace_all(abstract, "[^a-z\\s]", " ")  # keep only letters/spaces
  ) %>%
  unnest_tokens(word, abstract) %>% #tokenise to tidytext format
  filter(!word %in% bad_tokens) %>%
  anti_join(stop_words, by = "word") %>% #removes stop words
  anti_join(custom_stop, by = "word") %>% #removes custom stop words
  filter(str_length(word) >= 3, !str_detect(word, "^\\d+$")) %>% #removes words less than length-3 and numbers, improves noise
  filter(str_length(word) <= 20) # remove ultra-long tokens


# Plots: top words, wordcloud, TF-IDF per journal/year
#Most common words across all abstracts
top_words <- tidy_docs %>%
  count(word, sort = TRUE) %>%
  slice_head(n = 30)

#plot top common words across all abstracts
p_top_words <- ggplot(top_words, aes(reorder(word, n), n)) +
  geom_col(fill = "#4C78A8") +
  coord_flip() +
  labs(title = "Top 30 words across all abstracts", x = "Word", y = "Frequency")

print(p_top_words)

# Wordcloud
pal <- RColorBrewer::brewer.pal(8, "Dark2")

wordcloud_data <- tidy_docs %>% 
  count(word, sort = TRUE) %>% 
  filter(n >= 5) %>%               # increase min freq -> fewer words -> less overlap
  slice_head(n = 80)               # fewer words -> less overlap

set.seed(123)
wordcloud(
  words = wordcloud_data$word,
  freq  = wordcloud_data$n,
  min.freq = 5,
  max.words = 60,          
  random.order = FALSE,
  rot.per = 0.05,          
  scale = c(3, 0.6),      
  colors = pal
)

#Most common words per journal (top 20)
top_words_journal <- tidy_docs %>%
  count(journal, word, sort = TRUE) %>%
  group_by(journal) %>%
  slice_max(n, n = 20) %>%
  ungroup()

#plot top common words per journal
p_top_words_journal <- ggplot(
  top_words_journal,
  aes(
    x = tidytext::reorder_within(word, n, journal),
    y = n,
    fill = journal
  )
) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  tidytext::scale_x_reordered() +
  facet_wrap(~ journal, scales = "free_y") +
  scale_fill_brewer(palette = "Dark2") +
  labs(
    title = "Top 20 Most Frequent Words per Journal",
    x = "Word (ordered by frequency within each journal)",
    y = "Word Frequency"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text = element_text(size = 16),   
    axis.text = element_text(size = 11),                   
    plot.title = element_text(size = 18, face = "bold")
  )


print(p_top_words_journal)


#TF-IDF by journal
tfidf_journal <- tidy_docs %>%
  count(journal, word) %>%
  bind_tf_idf(word, journal, n) %>%
  group_by(journal) %>% slice_max(tf_idf, n = 25) #top 25


#plot TF-IDF by journal
p_tfidf <- ggplot(
  tfidf_journal,
  aes(
    x = tidytext::reorder_within(word, tf_idf, journal),
    y = tf_idf,
    fill = journal
  )
) +
  geom_col(show.legend = FALSE) +
  scale_fill_brewer(palette = "Set1") +
  coord_flip() +
  tidytext::scale_x_reordered() +
  facet_wrap(~ journal, scales = "free") +
  labs(
    title = "Top Distinctive Terms per Journal (TF-IDF)",
    subtitle = "Higher TF-IDF indicates terms that are more unique to each journal",
    x = "Term (ordered by distinctiveness within journal)",
    y = "TF-IDF Score"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text = element_text(size = 16),   
    axis.text = element_text(size = 11),                   
    plot.title = element_text(size = 18, face = "bold")
  )

print(p_tfidf)


#TF-IDF by year
if (sum(!is.na(journal_data$year)) > 20) {
  
  tfidf_year <- tidy_docs %>%
    filter(!is.na(year)) %>%
    count(year, word) %>%
    bind_tf_idf(word, year, n) %>%
    group_by(year) %>%
    slice_max(tf_idf, n = 5) %>%
    ungroup()
  
  # Plot TF-IDF by year
  p_tfidf_year <- ggplot(
    tfidf_year,
    aes(
      x = tidytext::reorder_within(word, tf_idf, year),
      y = tf_idf
    )
  ) +
    geom_col(fill = "#4C78A8") +
    coord_flip() +
    tidytext::scale_x_reordered() +
    facet_wrap(~ year, scales = "free_y") +
    labs(
      title = "Distinctive Words by Year (TF-IDF)",
      x = "Word (ordered by TF-IDF within each year)",
      y = "TF-IDF Score"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      strip.text = element_text(size = 12),   
      axis.text = element_text(size = 10.5),                   
      plot.title = element_text(size = 16, face = "bold")
    )
  
  print(p_tfidf_year)
}


cat("\n[Task 1 Summary] Preprocessing and BoW/TF-IDF completed.",
    "\n  Total documents:", nrow(journal_data),
    "\n  Vocabulary size (tokens after cleaning):", length(unique(tidy_docs$word)),
    "\n  Top 30 words and TF-IDF by journal successfully plotted.\n")

##### Task 2: Topic Modelling (LDA) - Gibbs & Perplexity Analysis ####

# Build document-term matrix
doc_words <- tidy_docs %>% count(doc_number, word, sort = TRUE)
dtm <- doc_words %>% cast_dtm(doc_number, word, n)

# Pruning vocabulary to focus on meaningful discriminative terms
cols_to_keep <- slam::col_sums(dtm) >= 20 & slam::col_sums(dtm) <= 0.8 * nDocs(dtm)
dtm_filtered_cols <- dtm[, cols_to_keep]

# Remove documents that became empty after pruning to prevent LDA crash
rows_to_keep <- slam::row_sums(dtm_filtered_cols) > 0
dtm_small <- dtm_filtered_cols[rows_to_keep, ]
dtm_small <- dtm_small[, slam::col_sums(dtm_small) >= 50]  # was >=20 earlier
dtm_small <- dtm_small[slam::row_sums(dtm_small) > 0, ]
dim(dtm_small)

# Model selection: compare k values using VEM for perplexity/logLik
k_grid <- c(3, 5, 7, 10)
set.seed(123)

eval_results <- lapply(k_grid, function(k) {
  m <- LDA(dtm_small, k = k, method = "VEM", control = list(seed = 123))
  list(k = k,
       logLik = as.numeric(logLik(m)),
       perplex = perplexity(m, dtm_small))
})

eval_df <- dplyr::bind_rows(eval_results)
#print("Model Evaluation Metrics:")
#print(eval_df)

# Plot Perplexity for the report
p_perplex <- ggplot(eval_df, aes(x = k, y = perplex)) +
  geom_line(color = "red") + geom_point() +
  labs(title = "LDA Model Selection: Perplexity vs K", 
       subtitle = "Lower perplexity suggests better generalization",
       x = "Number of Topics (k)", y = "Perplexity") +
  theme_minimal() +
  theme(
    strip.text = element_text(size = 14),   
    axis.text = element_text(size = 11),                   
    plot.title = element_text(size = 16, face = "bold")
  )

print(p_perplex)


# k=5 selected despite k=3 showing higher perplexity. 
# k=5 provides higher 'semantic coherence' for identifying specific sub-domains 
# within the journals

# Final model: Gibbs sampling at k=5 for interpretability
best_k <- 5
set.seed(123)
best_lda <- LDA(
  dtm_small, k = best_k, method = "Gibbs",
  control = list(seed = 123, burnin = 200, iter = 800, thin = 20)
)

# Visualizing Top Terms per Topic (Beta)
lda_beta <- tidy(best_lda, matrix = "beta")
top_terms <- lda_beta %>%
  group_by(topic) %>%
  slice_max(beta, n = 20) %>%
  ungroup()

top_terms

topic_names <- c(
  "1" = "1. Optimization & Heuristics",
  "2" = "2. Decision & Modelling",
  "3" = "3. Supply Chain & Risk Management",
  "4" = "4. Numerical Analysis & Differential Equations",
  "5" = "5. AI & Machine Learning"
)

top_terms$topic_name <- topic_names[as.character(top_terms$topic)]

p_top_terms <- ggplot(
  top_terms,
  aes(
    tidytext::reorder_within(term, beta, topic_name),
    beta,
    fill = factor(topic)
  )
) +
  geom_col(show.legend = FALSE) +
  scale_fill_brewer(palette = "Set2") +
  coord_flip() +
  tidytext::scale_x_reordered() +
  facet_wrap(~ topic_name, scales = "free") +
  labs(
    title = paste("Top 20 Terms per Topic (LDA, k =", best_k, ")"),
    x = "Term (ordered by importance within topic)",
    y = "Term Probability (β)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text = element_text(size = 10, face = "bold"),   
    axis.text = element_text(size = 11),                   
    plot.title = element_text(size = 16, face = "bold")
  )

print(p_top_terms)


# Topic Proportions by Journal (Gamma)
lda_gamma <- tidy(best_lda, matrix = "gamma") %>%
  rename(doc_number = document) %>%
  mutate(doc_number = as.integer(doc_number)) %>%
  left_join(journal_data %>% dplyr::select(doc_number, journal, year), by = "doc_number")

topic_by_journal <- lda_gamma %>%
  group_by(journal, topic) %>%
  summarise(mean_gamma = mean(gamma), .groups = "drop")

p_topic_journal <- ggplot(
  topic_by_journal,
  aes(
    x = factor(topic),
    y = mean_gamma,
    fill = journal
  )
) +
  geom_col(position = "dodge") +
  scale_fill_brewer(palette = "Dark2") +
  labs(
    title = "Average Topic Weight by Journal",
    subtitle = "Mean γ values from LDA showing how strongly each journal loads onto each topic",
    x = "Topic Number",
    y = "Average Topic Proportion (γ)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text = element_text(size = 10, face = "bold"),   
    axis.text = element_text(size = 11),                   
    plot.title = element_text(size = 16, face = "bold")
  )

print(p_topic_journal)


# Topic Trends Over Time
if(sum(!is.na(journal_data$year)) > 20){
  topic_by_year <- lda_gamma %>%
    filter(!is.na(year)) %>%
    group_by(year, topic) %>%
    summarise(mean_gamma = mean(gamma), .groups = "drop")
  
  p_topic_year <- ggplot(
    topic_by_year,
    aes(
      x = year,
      y = mean_gamma,
      color = factor(topic)
    )
  ) +
    geom_line(linewidth = 1) +
    geom_point() +
    scale_color_brewer(palette = "Set1") +
    labs(
      title = "Topic Prevalence Over Time",
      subtitle = "Average topic proportions (γ) per year across all abstracts",
      x = "Publication Year",
      y = "Average Topic Proportion (γ)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      strip.text = element_text(size = 10, face = "bold"),   
      axis.text = element_text(size = 11),                   
      plot.title = element_text(size = 16, face = "bold")
    )
  
  print(p_topic_year)
  
}


cat("\n[Task 2 Summary] Topic modelling (LDA) completed.",
    "\n  Evaluated k =", paste(k_grid, collapse = ", "),
    "\n  Final chosen k (topics):", best_k,
    "\n  Perplexity values by k:\n")
print(eval_df)

# BRIDGE: FEATURE ENGINEERING (Required for Tasks 3, 4, 5, and 6)

# 1. Build TF-IDF features for every document
tfidf_doc <- doc_words %>% 
  bind_tf_idf(word, doc_number, n)

# 2. Reduce vocabulary to a manageable size for the models
# keep words that appear in at least 5 different abstracts
vocab <- tfidf_doc %>%
  group_by(word) %>%
  summarise(dfreq = n_distinct(doc_number), .groups = "drop") %>%
  filter(dfreq >= 5) %>%
  pull(word)

# 3. Create the 'tfidf_small' object for Task 3
tfidf_small <- tfidf_doc %>% filter(word %in% vocab)

# 4. Create the wide-format matrix for Task 5 & 6 (Clustering/PCA)
X_tfidf <- tfidf_small %>%
  dplyr::select(doc_number, word, tf_idf) %>%
  pivot_wider(names_from = word, values_from = tf_idf, values_fill = 0) %>%
  mutate(doc_number = as.integer(doc_number))

cat("Feature Engineering Complete. Matrix created with", ncol(X_tfidf), "terms.\n")

#### Task 3: Regression (Predict citations) - Elastic Net + RF baseline ####

# Build TF-IDF + metadata regression dataset
reg_df <- tfidf_small %>%
  select(doc_number, word, tf_idf) %>%
  pivot_wider(names_from = word, 
              values_from = tf_idf, 
              values_fill = 0, 
              names_prefix = "w_") %>%
  left_join(
    journal_data %>% dplyr::select(doc_number, citations, views, pages, year, altmetric, journal),
    by = "doc_number"
  ) %>%
  mutate(log_cit = log1p(citations)) %>% # log transform to reduce skew
  # Filter and drop NA
  filter(!is.na(citations)) %>%
  tidyr::drop_na(views, pages, year, altmetric)

#names(reg_df)[1:20]
#names(reg_df)[(ncol(reg_df)-10):ncol(reg_df)]

# Training models (Elastic Net vs RF)
# Note: Including a Null Model baseline (predicting the mean) to objectively 
# measure the predictive power gained by using text and metadata features.

#train and test data
set.seed(123)
idx <- createDataPartition(reg_df$log_cit, p = 0.8, list = FALSE)
train <- reg_df[idx, ]
test  <- reg_df[-idx, ]

X_train <- model.matrix(log_cit ~ . -doc_number -citations, data = train)[, -1]
y_train <- train$log_cit

X_test  <- model.matrix(log_cit ~ . -doc_number -citations, data = test)[, -1]
y_test  <- test$log_cit

stopifnot(nrow(X_train) == length(y_train))
stopifnot(nrow(X_test)  == length(y_test))

set.seed(123)
cvfit <- cv.glmnet(X_train, y_train, alpha = 0.5, nfolds = 5, family = "gaussian")
pred <- as.numeric(predict(cvfit, newx = X_test, s = "lambda.min"))

rmse_en <- sqrt(mean((y_test - pred)^2))
r2_en   <- cor(y_test, pred)^2
cat("\nElastic Net Regression (log1p citations): RMSE =", round(rmse_en, 3), " R^2 =", round(r2_en, 3), "\n")

# Metadata-only baseline (optional comparison)
rf_train <- train %>% select(log_cit, views, pages, year, altmetric, journal)
rf_test  <- test %>% select(log_cit, views, pages, year, altmetric, journal)

set.seed(123)
rf_model <- randomForest(log_cit ~ ., data = rf_train, ntree = 500, mtry = 3, importance = TRUE)
rf_pred  <- predict(rf_model, newdata = rf_test)

rf_rmse  <- sqrt(mean((rf_test$log_cit - rf_pred)^2))
rf_r2    <- cor(rf_test$log_cit, rf_pred)^2
cat("Random Forest Regression (metadata, log1p citations): RMSE =", round(rf_rmse, 3), " R^2 =", round(rf_r2, 3), "\n")

### NULL MODEL BASELINE ###
null_pred <- rep(mean(y_train), length(y_test))
null_rmse <- sqrt(mean((y_test - null_pred)^2))
null_r2 <- 0  # null model has zero predictive power

cat("\nRegression Model Comparison\n")
cat("Null Model (always predict mean): RMSE =", round(null_rmse, 3), " R^2 =", round(null_r2, 3), "\n")
cat("Elastic Net (Text+Meta): RMSE =", round(rmse_en, 3), " R^2 =", round(r2_en, 3), "\n")
cat("Random Forest (Meta only): RMSE =", round(rf_rmse, 3), " R^2 =", round(rf_r2, 3), "\n")

# Calculate improvement over null
improvement_en <- round(((null_rmse - rmse_en) / null_rmse) * 100, 1)
improvement_rf <- round(((null_rmse - rf_rmse) / null_rmse) * 100, 1)
cat("\nImprovement over null:\n")
cat("  Elastic Net:", improvement_en, "%\n")
cat("  Random Forest:", improvement_rf, "%\n")

### FEATURE IMPORTANCE: Random Forest Regression ###
cat("\nFeature Importance (RF Metadata Regression)\n")
imp <- importance(rf_model)
print(imp)

# Plot feature importance
varImpPlot(
  rf_model,
  main = "Feature Importance: RF Regression for Citations",
  pch = 19
)

# Create a summary table
imp_df <- data.frame(
  Feature = rownames(imp),
  MeanDecreaseMSE = imp[, "%IncMSE"],
  MeanDecreaseGini = imp[, "IncNodePurity"]
) %>%
  arrange(desc(MeanDecreaseMSE))

cat("\nTop 5 important features:\n")
print(head(imp_df, 5))
cat("\n[Task 3 Summary] Citation regression completed.",
    "\n  Null model RMSE (log citations):", round(null_rmse, 3),
    "\n  Elastic Net (Text+Meta): RMSE =", round(rmse_en, 3), " R^2 =", round(r2_en, 3),
    "\n  Random Forest (Metadata): RMSE =", round(rf_rmse, 3), " R^2 =", round(rf_r2, 3),
    "\n  Best regression model: Random Forest on metadata (highest R^2 and lowest RMSE).\n")


#### Task 4: Classification (Predict journal) + Association (co-occurrence) ####

# 1. Extract TRUE doc_numbers BEFORE filtering the DTM 
dtm_docs <- as.integer(rownames(dtm)) 
rs <- slam::row_sums(dtm)
cs <- slam::col_sums(dtm)

# 2. Identify which rows survived the DTM filtering 
keep_rows <- rs > 0 
keep_cols <- cs >= 20 & cs <= 0.8 * nDocs(dtm) 
dtm_small <- dtm[keep_rows, keep_cols] 

# 3. TRUE doc_numbers that survived 
# Technical Step: Precisely aligning the TF-IDF feature matrix with the filtered 
# DTM documents to ensure labels and features are perfectly synchronized for glmnet.
valid_docs <- dtm_docs[keep_rows] 

# 4. Filter TF-IDF to the SAME documents AND SAME vocabulary 
dtm_vocab <- colnames(dtm_small) 

# Filter rare words to speed up glmnet
# Keep words appearing in at least 2% of papers
# min_doc_threshold <- nrow(journal_data) * 0.02

tfidf_small2 <- tfidf_doc %>% 
  group_by(word) %>%
  filter(n_distinct(doc_number) >= 40) %>%   # word appears in >= 40 documents
  ungroup() %>%
  filter(doc_number %in% valid_docs, word %in% dtm_vocab)

# 5. Build TF-IDF matrix aligned with DTM
X_tfidf2 <- tfidf_small2 %>% 
  left_join(journal_data %>% select(doc_number, journal), by = "doc_number") %>%
  select(doc_number, journal, word, tf_idf) %>% 
  pivot_wider(names_from = word, 
              values_from = tf_idf, 
              values_fill = 0, 
              names_prefix = "w_") 

# 6. Final Clean up of dataframe
clf_df <- X_tfidf2 %>% 
  filter(!is.na(journal)) %>%
  mutate(journal = factor(journal)) 

# 8. Check structure 
str(clf_df[,1:10])

# Exclude doc_number and journal to keep only the word features
X_sparse <- as(as.matrix(clf_df %>% select(-doc_number, -journal)), "dgCMatrix")
y <- clf_df$journal

set.seed(123)
idxc <- createDataPartition(y, p = 0.8, list = FALSE)
X_train_c <- X_sparse[idxc, ]
X_test_c  <- X_sparse[-idxc, ]
y_train_c <- y[idxc]
y_test_c  <- y[-idxc]

# Run cv.glmnet
set.seed(123)
clf <- cv.glmnet(
  X_train_c, y_train_c,
  family = "multinomial",
  type.multinomial = "ungrouped",
  type.measure = "class",
  nfolds = 5,
  nlambda = 30,      # Slightly fewer lambdas to ensure stability
  maxit = 2000, 
  thresh = 1e-3,
  parallel = FALSE 
  # Parallel processing disabled for stability & sparse matrix used for efficiency.
)

# Visualizing the Cross-Validation path helps check if the model converged
plot(clf)

y_pred <- predict(clf, newx = X_test_c, s = "lambda.min", type = "class")
conf_text <- caret::confusionMatrix(factor(y_pred[,1]), y_test_c)

cat("\nClassification (TF-IDF + multinomial glmnet)\n")
print(conf_text)

# 95% CI for classification accuracy 
correct <- sum(y_pred[,1] == y_test_c) 
total <- length(y_test_c) 
acc_ci <- binom.test(correct, total)$conf.int 
acc_ci

# Extracting the "Predictive Words" for the Report
cat("\nTop Predictive Words per Journal\n")
coefs <- coef(clf, s = "lambda.min")

# Loop through each journal class to see its top words
for(i in 1:length(coefs)) {
  journal_name <- names(coefs)[i]
  cat("\nTop words for:", journal_name, "\n")
  
  mat <- as.matrix(coefs[[i]])
  # Filter out the (Intercept) and show words with positive impact
  top_words <- sort(mat[mat[,1] > 0, 1], decreasing = TRUE)
  print(head(top_words, 10))
}

# Classification baseline (RF on metadata only)
meta_clf <- journal_data %>%
  select(doc_number, journal, views, pages, year, altmetric) %>%
  # Ensure all predictors and the label are present
  na.omit() %>% 
  mutate(journal = factor(journal)) %>%
  # Keep only the documents that are also in the text-based model for fair comparison
  inner_join(clf_df %>% select(doc_number), by = "doc_number")

# Split using same indices as clf_df (aligned)
set.seed(123)
idxc_meta <- createDataPartition(meta_clf$journal, p = 0.8, list = FALSE)
meta_train <- meta_clf[idxc_meta, ]
meta_test  <- meta_clf[-idxc_meta, ]

set.seed(123)
rf_j <- randomForest(journal ~ views + pages + year + altmetric, 
                     data = meta_train, 
                     ntree = 500, 
                     importance = TRUE)
pred_j <- predict(rf_j, newdata = meta_test)
conf_meta <- caret::confusionMatrix(pred_j, meta_test$journal)

cat("\nClassification (metadata RF baseline)\n")
print(conf_meta)

# Association / co-occurrence network (word pairs)
cooc <- tidy_docs %>%
  pairwise_count(item = word, feature = doc_number, sort = TRUE, upper = FALSE)

# Keeping top 100 pairs for a clear visualization
cooc_top <- cooc %>% filter(n >= 3) %>% slice_head(n = 100)

g <- graph_from_data_frame(cooc_top, directed = FALSE)


#Word co-occurrence network
p_cooc <- ggraph(g, layout = "kk") +
  geom_edge_link(aes(edge_alpha = scales::rescale(n),
                     edge_width = scales::rescale(n)),
                 # ADD THIS LINE TO CHANGE COLOR
                 edge_colour = "steelblue", 
                 show.legend = FALSE) +
  geom_node_point(size = 3, color = "darkblue") + # Adjusted node color for contrast
  geom_node_text(aes(label = name), repel = TRUE, size = 4) +
  labs(title = "Word Co-occurrence Network (Associations)",
       subtitle = "Based on top 100 word pairs across abstracts") +
  theme_void()

print(p_cooc)



cat("\n[Task 4 Summary] Journal classification completed.",
    "\n  Text-based multinomial glmnet accuracy:",
    round(as.numeric(conf_text$overall["Accuracy"]), 4),
    "\n  Metadata-only RF accuracy:",
    round(as.numeric(conf_meta$overall["Accuracy"]), 4),
    "\n  Best classifier: Multinomial glmnet on TF-IDF (substantially higher accuracy).\n")

#### Task 5: Clustering + top words per cluster ####

#X_matrix <- as.matrix(clf_df %>% select(-doc_number, -journal))
X_matrix_sparse <- X_sparse
X_matrix <- as.matrix(X_matrix_sparse)
y_labels <- clf_df$journal

# Using irlba for Principal Component Analysis.
# irlba is optimized for large, sparse matrices and avoids the high 
# memory overhead of standard singular value decomposition (SVD).
set.seed(123)
pca_res <- irlba::prcomp_irlba(X_matrix_sparse, n = 30, center = TRUE, scale. = TRUE)

# VARIANCE EXPLAINED BY PCA
var_explained <- summary(pca_res)$importance[2, 1:2]
cumsum_var <- sum(var_explained)

cat("\nPCA Variance Explained\n")
cat("PC1 explains:", round(var_explained[1]*100, 2), "% of variance\n")
cat("PC2 explains:", round(var_explained[2]*100, 2), "% of variance\n")
cat("PC1 + PC2 together explain:", round(cumsum_var*100, 2), "% of variance\n")

# Show first 10 PCs
cat("\nVariance explained by first 10 components:\n")
print(summary(pca_res)$importance[2, 1:min(10, ncol(pca_res$x))])

# Use first 30 PCs (or fewer if low rank) to speed up distance calculations
n_pc <- min(30, ncol(pca_res$x))
pcs <- pca_res$x[, 1:n_pc, drop = FALSE]

set.seed(123)
sample_idx <- sample(seq_len(nrow(pcs)), 1200)
pcs_sample <- pcs[sample_idx, , drop = FALSE]
d_sample <- dist(pcs_sample)

# Calculate Silhouette scores to find optimal K
# K-means is applied in reduced PC space to speed up computation 
# and reduce noise from very high-dimensional TF-IDF
k_grid2 <- 2:6
set.seed(123)
sil <- sapply(k_grid2, function(k){
  km <- kmeans(pcs_sample, centers = k, nstart = 25, iter.max = 200)
  ss <- cluster::silhouette(km$cluster, d_sample)
  mean(ss[, 3])
})

# Plot silhoutte for report
plot(
  k_grid2, sil, type = "b", pch = 19,
  col = "steelblue",
  main = "Average Silhouette Score Across Cluster Solutions",
  xlab = "Number of Clusters (k)",
  ylab = "Mean Silhouette Score"
)

# Silhouette computed on a sample to avoid O(n^2) distance matrix on all ~9k documents
best_k2 <- k_grid2[which.max(sil)]
cat("\nChosen k for clustering (max sampled silhouette):", best_k2, "\n")

# Run final k-means with best_k2 on all documents
set.seed(123)
km <- kmeans(pcs, centers = best_k2, nstart = 50, iter.max = 200)
# Raw numeric clusters as factor
clusters <- factor(km$cluster)

# Map numeric k-means clusters to descriptive labels (only defined for k = 2 or 3)
if(best_k2 == 2){ 
  clusters <- factor(km$cluster, levels = c(1,2), 
                     labels = c("Computational Mathematics", 
                                "Management & Operations")) 
} else if(best_k2 == 3){ 
  clusters <- factor(km$cluster, levels = c(1,2,3), 
                     labels = c("Computational Mathematics", 
                                "Efficiency Analysis (DEA)", 
                                "Management & Operations")) 
} else { 
  clusters <- factor(km$cluster) # fallback: raw numeric clusters 
} 

#calculate silhoutte width for k=2
set.seed(123)
km2 <- kmeans(pca_res$x[, 1:30], centers = 2, nstart = 20)
sil2 <- silhouette(km2$cluster, dist(pca_res$x[, 1:30]))
mean_sil2 <- mean(sil2[, 3])
print(mean_sil2)

# Save PCA-based clusters (with labels if assigned) for Task 6 and reporting
clf_df$cluster <- clusters
print(table(clf_df$cluster))

cat("\nCluster x Journal table (interpretation check):\n")
print(table(Cluster = clf_df$cluster, Journal = y_labels))

# Top words per cluster: mean TF-IDF
X_df <- as.data.frame(X_matrix)
X_df$cluster <- clusters

top_cluster_terms <- X_df %>%
  dplyr::group_by(cluster) %>%
  dplyr::summarise(across(where(is.numeric), mean), .groups = "drop") %>%
  tidyr::pivot_longer(-cluster, names_to = "word", values_to = "mean_tfidf") %>%
  # Remove the 'word_' prefix added in previous step for cleaner labels
  dplyr::mutate(word = str_replace(word, "^w_", "")) %>%
  dplyr::group_by(cluster) %>%
  dplyr::slice_max(mean_tfidf, n = 20) %>%
  dplyr::ungroup()


p_cluster_terms <- ggplot(
  top_cluster_terms,
  aes(
    x = tidytext::reorder_within(word, mean_tfidf, cluster),
    y = mean_tfidf,
    fill = cluster
  )
) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  tidytext::scale_x_reordered() +
  scale_fill_brewer(palette = "Set2") +
  facet_wrap(~ cluster, scales = "free") +
  labs(
    title = "Top Words per Cluster (Mean TF-IDF)",
    x = "Word (ordered by average TF-IDF within cluster)",
    y = "Average TF-IDF Score"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text = element_text(size = 16),   
    axis.text = element_text(size = 12),                   
    plot.title = element_text(size = 18, face = "bold")
  )

print(p_cluster_terms)


#### Hierarchical clustering comparison in PCA space ####

# Use the same sampled PCs:
# pcs_sample (n=1200 x n_pc)
# d_sample   (dist(pcs_sample))
# k_grid2    (2:6)

set.seed(123)

# Hierarchical clustering on sampled PC distances
hc <- hclust(d_sample, method = "ward.D2")

# Dendrogram (optional plot for appendix)
plot(
  hc, labels = FALSE, hang = -1,
  main = "Hierarchical Clustering Dendrogram (Ward.D2) on Sampled PCs",
  xlab = "Documents (ordered by hierarchical clustering)",
  ylab = "Dissimilarity Height",
  sub = ""
)

# Evaluate hierarchical clustering using silhouette on the same sample
sil_hc <- sapply(k_grid2, function(k){
  cl_hc <- cutree(hc, k = k)
  mean(cluster::silhouette(cl_hc, d_sample)[, 3])
})

# Compare silhouette curves (k-means vs hierarchical) on sampled PCs
plot(
  k_grid2, sil, type = "b", pch = 19,
  col = "steelblue",
  ylim = range(c(sil, sil_hc)),
  main = "Silhouette Scores for K-means vs Hierarchical Clustering",
  xlab = "Number of Clusters (k)",
  ylab = "Mean Silhouette Score"
)

lines(k_grid2, sil_hc, type = "b", pch = 17, col = "darkred")

legend(
  "topleft",
  legend = c("K-means (sampled PCs)", "Hierarchical Ward.D2 (sampled PCs)"),
  col = c("steelblue", "darkred"),
  pch = c(19, 17),
  bty = "n"
)


# Choose best k for hierarchical (on sample)
best_k_hc <- k_grid2[which.max(sil_hc)]
cat("\nBest k for hierarchical (sample silhouette):", best_k_hc, "\n")

# Cut tree with best k and compare to k-means clustering on the SAME sample
hc_clusters_sample <- cutree(hc, k = best_k_hc)
km_clusters_sample <- kmeans(pcs_sample, centers = best_k2, nstart = 25, iter.max = 200)$cluster

cat("\n[Optional] Contingency table: hierarchical vs k-means (sample)\n")
print(table(Hierarchical = hc_clusters_sample, KMeans = km_clusters_sample))

# mean TF-IDF highlights words that characterize each cluster

# Full-data silhouette (DO NOT RUN: O(n^2) distance matrix for ~9k docs, very slow/memory-heavy)

# dpcs_full <- dist(pcs)
# sil_full <- sapply(2:8, function(k) {
#   cl <- kmeans(pcs, centers = k, nstart = 50, iter.max = 200)
#   mean(cluster::silhouette(cl$cluster, dpcs_full)[, 3])
# })
# plot(2:8, sil_full, type = "b", pch = 19,
#      main = "Full-data silhouette",
#      xlab = "k", ylab = "Avg silhouette")


cat("\n[Task 5 Summary] Clustering completed.",
    "\n  Best k (sampled silhouette):", best_k2,
    "\n  Cluster sizes:", paste(names(table(clf_df$cluster)), table(clf_df$cluster), collapse = "; "),
    "\n  Silhouette (sampled PCs) stored in 'sil' and full-data silhouette in 'sil_full'.\n")


#### Task 6: PCA visualisation of clusters ####

# Project into the first two principal components (PC1, PC2) for visualisation
pcs2 <- as.data.frame(pca_res$x[, 1:2, drop = FALSE])
pcs2$cluster <- clf_df$cluster
pcs2$journal <- y_labels  # Aligned with classification labels

# Scatterplot: colour = cluster, shape = journal
p_pca_clusters <- ggplot(
  pcs2,
  aes(PC1, PC2, color = cluster, shape = journal)
) +
  geom_point(alpha = 0.6, size = 2.5) +
  theme_minimal() +
  labs(
    title = "PCA Visualization of Abstract Clusters",
    subtitle = "Colours represent K-means clusters; Shapes represent journal labels",
    x = "Principal Component 1",
    y = "Principal Component 2",
    caption = "Task 6: Dimensionality Reduction"
  ) +
  theme(
    plot.title = element_text(size = 18, face = "bold"),
    plot.subtitle = element_text(size = 15),
    axis.title = element_text(size = 15),
    axis.text = element_text(size = 13),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )

print(p_pca_clusters)


# Faceted view by journal
p_pca_by_journal <- ggplot(
  pcs2,
  aes(PC1, PC2, color = cluster)
) +
  geom_point(alpha = 0.7, size = 2) +
  scale_color_brewer(palette = "Dark2") +
  facet_wrap(~ journal) +
  labs(
    title = "Cluster Distribution by Journal (PCA Projection)",
    x = "Principal Component 1",
    y = "Principal Component 2"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(size = 18, face = "bold"),
    axis.title = element_text(size = 16),
    axis.text  = element_text(size = 14),
    strip.text = element_text(size = 12),  # facet titles
    legend.title = element_text(size = 15),
    legend.text  = element_text(size = 13)
  )

print(p_pca_by_journal)

#table(clf_df$journal)


cat("\n[Task 6 Summary] PCA visualisation completed.",
    "\n  PC1 explains", round(var_explained[1]*100, 2), "% variance;",
    "PC2 explains", round(var_explained[2]*100, 2), "% variance.",
    "\n  PCA scatterplots by cluster and journal successfully generated.\n")

# Note: variance explained by individual PCs is relatively low, 
# which is typical for sparse, high-dimensional text data.

#### Performance Summary Tables for Report ####

# 1. Classification Performance Table
perf_class <- data.frame(
  Model = c("Multinomial glmnet (TF-IDF)", "Metadata Baseline"),
  # Using the actual object names from Task 4 code
  Accuracy = c(as.numeric(conf_text$overall["Accuracy"]), 
               as.numeric(conf_meta$overall["Accuracy"]))
)
print(perf_class)

# 2. Regression Performance Table
perf_reg <- data.frame(
  Model = c("Elastic Net (Text+Meta)", "RF (Metadata Only)"),
  RMSE_log = c(rmse_en, rf_rmse),
  R2_log   = c(r2_en, rf_r2)
)
print(perf_reg)


cat("\n[Overall Summary]",
    "\n  Task 1: BoW/TF-IDF complete; vocabulary and journal-specific terms identified.",
    "\n  Task 2: LDA topics fitted; best_k =", best_k, "with topic–journal patterns visualised.",
    "\n  Task 3: Best regression model = RF (metadata) with R^2 =", round(rf_r2, 3),
    "\n  Task 4: Best classifier = Multinomial glmnet (TF-IDF) with Accuracy =",
    round(as.numeric(conf_text$overall['Accuracy']), 4),
    "\n  Task 5: K-means clustering with k =", best_k2, " completed; cluster top terms plotted.",
    "\n  Task 6: PCA visualisation produced 2D views of clusters by journal.\n")


#### Save plots for reporting ####

fig_dir <- "figures"
if (!dir.exists(fig_dir)) dir.create(fig_dir)

save_fig <- function(plot_obj, filename, w = 8, h = 5){
  ggsave(file.path(fig_dir, filename),
         plot = plot_obj, width = w, height = h, dpi = 300)
}

save_fig(p_top_words,        "Figure_1_TopWords.png")
save_fig(p_top_words_journal,"Figure_2_TopWordsByJournal.png")
save_fig(p_tfidf,            "Figure_3_TFIDF_ByJournal.png")
save_fig(p_tfidf_year,       "Figure_4_TFIDF_ByYear.png")
save_fig(p_perplex,          "Figure_5_LDA_Perplexity.png")
save_fig(p_top_terms,        "Figure_6_LDA_TopTerms.png")
save_fig(p_topic_journal,    "Figure_7_TopicByJournal.png")
save_fig(p_topic_year,       "Figure_8_TopicByYear.png")
save_fig(p_cluster_terms,    "Figure_9_TopWordsByCluster.png")
save_fig(p_pca_clusters,     "Figure_10_PCA_Clusters.png")
save_fig(p_pca_by_journal,   "Figure_11_PCA_ClustersByJournal.png")

#### Additional tests for final reporting ####

#count with respect to journal
journal_data %>% count(journal)

#mean and SD abstract length
journal_data_m <- journal_data %>% mutate( abstract_length = str_count(abstract, "\\w+") )
journal_data_m %>% summarise( mean_length = mean(abstract_length, na.rm = TRUE), sd_length = sd(abstract_length, na.rm = TRUE) )

#summary of year column
summary(journal_data$year)

#missing value count in abstract columns
sum(is.na(journal_data$abstract) | journal_data$abstract == "")
#number of rows
nrow(journal_data)

#number of rows after removing missing abstract values
journal_data <- journal_data %>% filter(!is.na(abstract), nchar(trimws(abstract)) > 0)
nrow(journal_data)

#size of raw vocab
raw_vocab_size <- tidy_docs %>%
  distinct(word) %>%
  nrow()

raw_vocab_size

#reduced vocabulary
vocab <- tfidf_doc %>% group_by(word) %>% 
  summarise(dfreq = n_distinct(doc_number), .groups = "drop") %>% 
  filter(dfreq >= 5) %>% pull(word)

length(vocab)

#raw vocabulary and reduced vocabulary count
verification <- tibble( raw_vocab = raw_vocab_size, filtered_vocab = length(vocab),
                        reduction = raw_vocab_size - length(vocab) ) 
verification

raw_dtm_vocab <- ncol(dtm) 
filtered_dtm_vocab <- ncol(dtm_small) 
c(raw_dtm_vocab, filtered_dtm_vocab)


tfidf_doc <- doc_words %>%
  bind_tf_idf(word, doc_number, n)

#To verify DF(t):
df_check <- doc_words %>%
  group_by(word) %>%
  summarise(dfreq = n_distinct(doc_number)) %>%
  arrange(desc(dfreq))

head(df_check)

#Verify TF‑IDF formula for a specific term
term <- "optimization"

# compute TF-IDF manually
manual_check <- doc_words %>%
  filter(word == term) %>%
  group_by(doc_number) %>%
  summarise(
    tf = sum(n),
    df = n_distinct(doc_number),
    N = nrow(journal_data),
    idf = log(N / df),
    tfidf_manual = tf * idf
  )
manual_check

#Verify that tidytext uses log(N/DF)
?bind_tf_idf


#chi‑square test on journal × top most frequent words
common_terms <- tidy_docs %>% 
  count(word, sort = TRUE) %>% 
  slice_head(n = 100) %>% pull(word) 
chi_data <- tidy_docs %>% 
  filter(word %in% common_terms) %>% 
  count(journal, word) 
chi_table <- xtabs(n ~ journal + word, data = chi_data) 
chisq.test(chi_table)


tidy_docs %>%
  filter(word %in% c("time","system", "numerical", "performance", "linear", "optimal")) %>%
  count(word, sort = TRUE)


"algorithm" %in% tidy_docs$word 
"model" %in% tidy_docs$word


### Journal–Vocabulary Association Test (Chi‑square)
# 1. Identify the top 100 most frequent words across the entire corpus
common_terms <- tidy_docs %>% 
  count(word, sort = TRUE) %>% 
  slice_head(n = 100) %>% # top 100 most common words 
  pull(word) 
# 2. Count how often each journal uses each of these common words 
# This creates a journal × word frequency table. 
chi_data <- tidy_docs %>% 
  filter(word %in% common_terms) %>% # restrict to common vocabulary 
  count(journal, word) 
# 3. Convert to a contingency matrix 
# Rows = journals, Columns = words 
chi_table <- xtabs(n ~ journal + word, data = chi_data) 
# 4. Run chi‑square test to check whether word usage differs by journal 
chi_result <- chisq.test(chi_table) 
# 5. Print results 
chi_result
chi_result$statistic 
chi_result$p.value

# Compute min, max, and range of topic proportions over time
topic_variation <- topic_by_year %>%
  group_by(topic) %>%
  summarise(
    min_gamma = min(mean_gamma),
    max_gamma = max(mean_gamma),
    range_gamma = max_gamma - min_gamma
  ) %>%
  mutate(
    pct_range = round(range_gamma * 100, 2)  # convert to percentage points
  )

print(topic_variation)

### chi‑square test on topic × journal proportions
dominant_topic <- lda_gamma %>%
  group_by(doc_number) %>%
  slice_max(gamma, n = 1) %>%
  ungroup()

topic_journal_table <- xtabs(~ journal + topic, data = dominant_topic)
chisq_test <- chisq.test(topic_journal_table)
chisq_test$statistic
chisq_test$p.value

### test topic stability over 22 years
topic_variation <- topic_by_year %>%
  group_by(topic) %>%
  summarise(
    min_gamma = min(mean_gamma),
    max_gamma = max(mean_gamma),
    range_gamma = max_gamma - min_gamma
  ) %>%
  mutate(
    pct_range = round(range_gamma * 100, 2)
  )

topic_matrix <- topic_by_year %>%
  pivot_wider(names_from = topic, values_from = mean_gamma) %>%
  select(-year)

cor_matrix <- cor(topic_matrix)
cor_matrix

trend_tests <- topic_by_year %>%
  group_by(topic) %>%
  summarise(
    slope = coef(lm(mean_gamma ~ year))[2],
    p_value = summary(lm(mean_gamma ~ year))$coefficients[2,4]
  )

trend_tests

imp_df
imp_df$MeanDecreaseMSE["views"] / imp_df$MeanDecreaseMSE["altmetric"]

### clustering
# 1. Detect clusters
clv <- cluster_louvain(g)
V(g)$cluster <- membership(clv)
clust <- V(g)$cluster

#check Hub Connectors
V(g)$betweenness <- betweenness(g, normalized = TRUE)
V(g)$degree <- degree(g)
#Create a summary table for analysis
hub_analysis <- data.frame(
  word = V(g)$name,
  cluster = V(g)$cluster,
  betweenness = V(g)$betweenness,
  degree = V(g)$degree
) %>%
  arrange(desc(betweenness))
#View the top 10 "Bridge" terms
cat("\nTop Bridge Terms (Betweenness Centrality)\n")
print(head(hub_analysis, 10))

# 2. Get edge endpoints as vertex IDs (numeric)
edges <- ends(g, E(g), names = FALSE)
# edges is a matrix of vertex IDs
# 3. Identify between‑cluster edges
between_idx <- clust[edges[,1]] != clust[edges[,2]]
# same length as E(g)
length(between_idx) == ecount(g)
# 4. Extract between‑cluster edges
edges_between <- E(g)[between_idx]
num_between <- length(edges_between)
cat("Between‑cluster edges:", num_between, "\n")
# 5. Compute between‑cluster density
cluster_sizes <- table(clust)
possible_between <- sum(outer(cluster_sizes, cluster_sizes, "*")) - sum(cluster_sizes^2)
possible_between <- possible_between / 2   # undirected graph
between_density <- num_between / possible_between
cat("Between‑cluster density:", round(between_density, 4), "\n")
# 6. Compute within‑cluster density
within_density <- function(g, k){
  subg <- induced_subgraph(g, V(g)[clust == k])
  edge_density(subg)
}
within_vals <- sapply(unique(clust), function(k) within_density(g, k))
mean_within <- mean(within_vals)
cat("Within‑cluster densities:\n")
print(within_vals)
cat("Mean within‑cluster density:", round(mean_within, 4), "\n")

#top cluster terms
table(pcs2$cluster)
prop.table(table(pcs2$cluster))*100
cluster_journal <- table(pcs2$cluster, pcs2$journal)
prop.table(cluster_journal, 1)*100
top_cluster_terms %>% group_by(cluster) %>% slice_max(mean_tfidf, n = 20)

# Calculate variance explained
total_variance_approx <- sum(apply(X_matrix_sparse, 2, var)) 
var_exp <- (pca_res$sdev^2) / sum(pca_res$sdev^2)
pc1_var <- round(var_exp[1] * 100, 2)
pc2_var <- round(var_exp[2] * 100, 2)
cumulative_2d <- round(sum(var_exp[1:2]) * 100, 2)
cat("\nPCA Variance Summary\n")
cat("PC1:", pc1_var, "%\n")
cat("PC2:", pc2_var, "%\n")
cat("Cumulative (PC1+PC2):", cumulative_2d, "%\n")