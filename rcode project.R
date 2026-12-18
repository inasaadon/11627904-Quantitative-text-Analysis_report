setwd("~/Desktop/final_report")

install.packages("tidyverse")
install.packages("streamR")
install.packages("quanteda")
install.packages("quanteda.textplots")
install.packages("quanteda.textstats")
install.packages("quanteda.textmodels")
install.packages("devtools")
install.packages("dplyr")
install.packages("writexl")
install.packages ("readxl")

library(tidyverse)
library(streamR)
library(quanteda)
library(quanteda.textplots)
library(quanteda.textstats)
library(quanteda.textmodels)
library(devtools)
library(dplyr)
library (writexl)
library (readxl)


#------DATA CLEANING----
BPD <- read_csv("bpd.csv")
set.seed(2025)

head (BPD)
names (BPD)
dim(BPD)
summary(BPD)

#check if there is any duplicate
sum(duplicated(BPD$ID))
any(duplicated(BPD$ID))

#check if there is any missing value
colSums(is.na(BPD))

#check rows that has missing values on both title and content
sum(is.na(BPD$Title) & is.na(BPD$Content))


#replace missing texts with empty strings
BPD$Title[is.na(BPD$Title)] <- ""
BPD$Content[is.na(BPD$Content)] <- ""

#create new column that combine title and content
BPD <- BPD %>%
  mutate(Text = paste(Title, Content, sep = "."))


#-----MANUALLY LABELLED POSTS

#randomly select 300 posts
sample_idx <- sample(
  seq_len(nrow(BPD)),
  size = min(300, nrow(BPD)))

#create the sample for manual labelling
label_sample <- BPD[sample_idx, ]

write_xlsx( label_sample,
  "BPD_manual_labelling.xlsx")

getwd()


#import the manually labelled set
labelled_BPD <- read_excel("BPD_manual_labelling1.xlsx")

# Check number of observations
dim (labelled_BPD)
# Check column names
names (labelled_BPD)
# Check first few rows
head(labelled_BPD)

#check category distribution
table (labelled_BPD$Category)

#convert categories into factors
labelled_BPD$Category <- factor(labelled_BPD$Category, levels = c("First-person", "Third-person", "General discussion/Others"))

#--------------TRAINING AND TEST SET SPLIT
#create training and test set
set.seed(2025)

#Randomly select 70% of labelled posts
idx <- sample(seq_len(nrow(labelled_BPD)),size = ceiling(0.7 * nrow(labelled_BPD)))

#Training dataset
train <- labelled_BPD[idx, ]

#Testing dataset
test <- labelled_BPD[-idx, ]

#Check number of posts in training and test set
nrow(train)
nrow(test)

#Check category distribution
table(train$Category)
table(test$Category)

#-------CREATE FIVE STRATIFIED FOLDS
folds <- createFolds(  train$Category, k = 5,returnTrain = FALSE)

#Check number of observations in each fold
sapply(folds, length)

#-------PREPARE TEXT DATA USING TF-IDF FOR 5 FOLD CROSS VALIDATION

#------------------Prepare the text data for the first fold
#Select Fold 1 as validation data
valid_idx <- folds[[1]]

#The other four folds become training data
train_idx_fold <- setdiff(seq_len(nrow(train)),valid_idx)

#Create training and validation datasets
fold_train <- train[train_idx_fold, ]
fold_valid <- train[valid_idx, ]

# Check number of posts
nrow(fold_train)
nrow(fold_valid)

#TOKENISATION
#Create tokens for training data
tokens_train <- tokens(corpus(fold_train$Text),
remove_punct = TRUE,remove_numbers = TRUE,remove_symbols = TRUE)
#Convert to lowercase
tokens_train <- tokens_tolower(tokens_train)

#Create tokens for validation data
tokens_valid <- tokens(corpus(fold_valid$Text),
                       remove_punct = TRUE,remove_numbers = TRUE,remove_symbols = TRUE)
# Convert to lowercase
tokens_valid <- tokens_tolower(tokens_valid)

#DFM
# Create DFM for training data
dfm_fold_train <- dfm(tokens_train)

# Create DFM for validation data
dfm_fold_valid <- dfm(tokens_valid)

# Check dimensions
dim(dfm_fold_train)
dim(dfm_fold_valid)

# Make validation DFM use the same words and column order as the training DFM
dfm_fold_valid <- dfm_match(dfm_fold_valid,features = featnames(dfm_fold_train))

#CONVERT DFM INTO SPARSE MATRICES
# Convert training and validation DFMs
x_train_counts <- as(dfm_fold_train, "dgCMatrix")
x_valid_counts <- as(dfm_fold_valid, "dgCMatrix")

#CALCULATE TF-IDF
# Calculate document frequency using training data
doc_freq <- Matrix::colSums(x_train_counts > 0)

#Calculate IDF
idf <- log((1 + nrow(x_train_counts)) /(1 + doc_freq)) + 1

#Apply TF-IDF to training data
x_train_tfidf <- x_train_counts %*%
  Matrix::Diagonal(x = idf)

#Apply the SAME IDF weights to validation data
x_valid_tfidf <- x_valid_counts %*%
  Matrix::Diagonal(x = idf)

# Check dimensions
dim(x_train_tfidf)
dim(x_valid_tfidf)

#Check first few values
x_train_tfidf[1:5, 1:5]

#Training labels
y_train <- fold_train$Category

#Validation labels
y_valid <- fold_valid$Category











#Tokenisation
#Pronouns to preserve
pronouns <- c( "i", "me", "my", "mine", "myself",
  "we", "us", "our", "ours", "ourselves",
  "he", "him", "his", "himself",
  "she", "her", "hers", "herself",
  "they", "them", "their", "theirs", "themselves")

#Remove other stopwords
custom_stopwords <- setdiff(stopwords("en"), pronouns)

#Tokenise
tok_final <- tokens(corp_final,
  remove_punct = TRUE,
  remove_symbols = TRUE,
  remove_numbers = TRUE,
  remove_url = TRUE) |>
  tokens_tolower() |>
  tokens_remove(custom_stopwords)

#Create DFM
dfm_final <- dfm(tok_final)
dim(dfm_final)

#Prepare clasification label
y_final <- factor(labelled_BPD$Category)
table(y_final)

#COMPARE SVM AND NB

#Create function for evaluation
evaluate_model <- function(actual, predicted, classes) {
  cm <- table(
    factor(predicted, levels = classes),
    factor(actual, levels = classes))
  tp <- diag(cm)
  
  precision <- ifelse(rowSums(cm) == 0,0,
    tp / rowSums(cm))
  
  recall <- ifelse(colSums(cm) == 0,0,
    tp / colSums(cm))
  
  f1 <- ifelse(
    precision + recall == 0,0,2 * precision * recall / (precision + recall))
  
  c(Accuracy = sum(tp) / sum(cm),
    Macro_Precision = mean(precision),
    Macro_Recall = mean(recall),
    Macro_F1 = mean(f1))}

# Store results
cv_comparison <- data.frame()
classes <- levels(y_final)

for (i in seq_along(folds)) {
  #Validation indices
  val_idx <- folds[[i]]
  
  #Training indices
  tr_idx <- setdiff(seq_len(nrow(labelled_BPD)),val_idx)
  
  #Create training and validation DFMs
  fold_tr <- dfm_final[tr_idx, ]
  fold_val <- dfm_final[val_idx, ]
  
  #Keep only features found in training
  fold_tr <- dfm_trim(fold_tr,min_docfreq = 1)
  
  #Match validation vocabulary to training
  fold_val <- dfm_match(fold_val,features = featnames(fold_tr))
  
  #Prepare labels
  y_fold_tr <- y_final[tr_idx]
  y_fold_val <- y_final[val_idx]
  
  # ---- MODEL 1: NAIVE BAYES

  nb_model <- textmodel_nb(fold_tr,y = y_fold_tr,distribution = "multinomial")
  nb_pred <- predict(nb_model,newdata = fold_val)
  
  nb_metrics <- evaluate_model(actual = y_fold_val,predicted = nb_pred,classes = classes)
  
  # ---------MODEL 2: SVM
  # -------------------------
  #Convert to sparse matrices
  counts_tr <- as(fold_tr, "dgCMatrix")
  counts_val <- as(fold_val, "dgCMatrix")
  
  #Calculate IDF from training fold
  doc_freq <- Matrix::colSums(counts_tr > 0)
  
  fold_idf <- log((1 + nrow(counts_tr)) /(1 + doc_freq)) + 1
  
  #Apply TF-IDF
  x_fold_tr <- counts_tr %*%
    Matrix::Diagonal(x = fold_idf)
  
  x_fold_val <- counts_val %*%
    Matrix::Diagonal(x = fold_idf)
  
  #Train linear SVM
  svm_model <- e1071::svm(x = x_fold_tr,
    y = y_fold_tr,
    kernel = "linear",
    type = "C-classification",
    cost = 1,
    scale = FALSE)
  
  #Predict validation data
  svm_pred <- predict(svm_model,
    newdata = x_fold_val)
  
  svm_metrics <- evaluate_model(actual = y_fold_val,
    predicted = svm_pred,
    classes = classes)
  
#---------SAVE RESULTS
  cv_comparison <- rbind(cv_comparison, data.frame(Fold = i,
      Model = "Naive Bayes",
      t(nb_metrics)),
    
    data.frame(Fold = i,
      Model = "SVM",
      t(svm_metrics)))}

#VIEW CROSS VALIDATION RESULT
cv_comparison

#CALCULATE AVERAGE PERFORMANCE
cv_summary <- cv_comparison |>
  group_by(Model) |>
  summarise(Mean_Accuracy = mean(Accuracy),
    Mean_Precision = mean(Macro_Precision),
    Mean_Recall = mean(Macro_Recall),
    Mean_F1 = mean(Macro_F1),
    .groups = "drop")

cv_summary


#--------TUNE CV PARAMETER
cost_values <- c(0.01, 0.1, 1, 10, 100)

library(e1071)
library(Matrix)
library(quanteda)

# Cost values to test
cost_values <- c(0.01, 0.1, 1, 10, 100)

# Store results
svm_tuning <- data.frame()

for (cost_value in cost_values) {fold_results <- data.frame()
  
  for (i in seq_along(folds)) {
    #Validation indices
    val_idx <- folds[[i]]
    #Training indices
    tr_idx <- setdiff( seq_len(nrow(dfm_final)), val_idx)
    
    #Training and validation DFMs
    fold_tr <- dfm_final[tr_idx, ]
    fold_val <- dfm_final[val_idx, ]
    
    #Keep training vocabulary only
    fold_tr <- dfm_trim(fold_tr,min_docfreq = 1)
    fold_val <- dfm_match(fold_val,features = featnames(fold_tr))
    
    #Convert to sparse matrices
    counts_tr <- as(fold_tr, "dgCMatrix")
    counts_val <- as(fold_val, "dgCMatrix")
    
    #Calculate IDF using training fold
    doc_freq <- Matrix::colSums(counts_tr > 0)
    fold_idf <- log((1 + nrow(counts_tr)) / (1 + doc_freq)) + 1
    
    #Apply TF-IDF
    x_fold_tr <- counts_tr %*%
      Matrix::Diagonal(x = fold_idf)
    
    x_fold_val <- counts_val %*%
      Matrix::Diagonal(x = fold_idf)
    
    #Train SVM with current cost
    svm_model <- e1071::svm(x = x_fold_tr,y = y_final[tr_idx],kernel = "linear",
      type = "C-classification", cost = cost_value, scale = FALSE)
    
    #Predict validation fold
    svm_pred <- predict(svm_model,newdata = x_fold_val)
    
    #Evaluate predictions
    metrics <- evaluate_model(actual = y_final[val_idx],
      predicted = svm_pred,classes = levels(y_final))
    
    # Store fold results
    fold_results <- rbind(fold_results,
      data.frame(Fold = i,Cost = cost_value,
        t(metrics)))}
  
  svm_tuning <- rbind(svm_tuning, fold_results)}

#AVERAGE PERFORMANCE FOR EACH COST
svm_tuning_summary <- svm_tuning |>
  group_by(Cost) |>
  summarise(
    Mean_Accuracy = mean(Accuracy),
    Mean_Precision = mean(Macro_Precision),
    Mean_Recall = mean(Macro_Recall),
    Mean_F1 = mean(Macro_F1),
    .groups = "drop")

svm_tuning_summary
best_cost


# Convert DFM into sparse matrix
x_final_counts <- as(dfm_final, "dgCMatrix")

# Calculate document frequency
doc_freq_final <- Matrix::colSums(x_final_counts > 0)

# Calculate IDF using all 300 posts
idf_final <- log(
  (1 + nrow(x_final_counts)) /
    (1 + doc_freq_final)
) + 1

# Apply TF-IDF
x_final <- x_final_counts %*%
  Matrix::Diagonal(x = idf_final)






#-------SPLIT INTO TRAINING AND TEST SET

#convert categories into factors
labelled_BPD$Category <- as.factor(labelled_BPD$Category)


#create training and test set
set.seed(2025)
  
#Randomly select 70% of labelled posts
  idx <- sample( seq_len(nrow(labelled_BPD)), size = ceiling(0.7 * nrow(labelled_BPD)))

#Training dataset
train <- labelled_BPD[idx, ]

#Testing dataset
test <- labelled_BPD[-idx, ]

#Check number of posts in training and test set
nrow(train)
nrow(test)

#Check category distribution
table(train$Category)
table(test$Category)

#check same posts dont appear in both training and test set
length(intersect(train$ID, test$ID))

#TEXT PREPROCESSING

#check head 
head(train$Text)
head(test$Text)

#Create training corpus
corp_tr <- corpus(train, text_field = "Text") 
#Create test corpus
corp_te <- corpus(test, text_field = "Text")

#check no. of corpus
ndoc (corp_te)
ndoc (corp_tr)

#tokenisation
tok_tr <- tokens(corp_tr, remove_punct = TRUE,remove_symbols = TRUE,remove_numbers = TRUE,remove_url = TRUE) |>
  tokens_tolower()
tok_te <- tokens(corp_te, remove_punct = TRUE,remove_symbols = TRUE,remove_numbers = TRUE,remove_url = TRUE) |>
  tokens_tolower()

#check tokenisation from the first test and training post
tok_tr[1]
tok_te[1]

#Create DFM
dfm_tr <- dfm(tok_tr)
dfm_te <- dfm(tok_te)
head(dfm_tr)
#Ensure train and test set have the same training vocab
dfm_te <- dfm_match(dfm_te, features = featnames(dfm_tr))

dim(dfm_te)
dim(dfm_tr)

#TF-IDF

#package to deal with large matrices
install.packages("Matrix")
library(Matrix)

#convert training DFM into a sparse matrix format called dgCMatrix
x_tr_counts <- as(dfm_tr, "dgCMatrix")
x_te_counts <- as(dfm_te, "dgCMatrix")

#calculate IDF using training data
doc_freq <- Matrix::colSums(x_tr_counts > 0)
idf <- log((1 + nrow(x_tr_counts)) / (1 + doc_freq)) + 1

#Apply TF-IDF
x_tr <- x_tr_counts %*% Matrix::Diagonal(x = idf)
x_te <- x_te_counts %*% Matrix::Diagonal(x = idf)


# Classification labels
y_tr <- factor(train$Category)
y_te <- factor(test$Category, levels = levels(y_tr))

dim(x_tr)
dim(x_te)

table(y_tr)
table(y_te)

#check if training and testing DFMs have exactly the same word features in the same order
identical(featnames(dfm_tr), featnames(dfm_te))

#x_tr: Training TF-IDF matrix
#x_te: Testing TF-IDF matrix
#y_tr: Training category labels
#y_te: Testing category labels

#TRAIN SVM 
install.packages("e1071")
library(e1071)

svm_mod <- e1071::svm(x=x_tr,
                      y = y_tr,
                      kernel = "linear",
                      type = "C-classification",
                      cost = 1, 
                      scale = FALSE)

#predict the categories of 90 testing posts using SVM
svm_pred <- predict(svm_mod,newdata = x_te)

#evaluate SVM model
install.packages("caret")
library(caret)

svm_results <- confusionMatrix(
  data = svm_pred,
  reference = y_te)

svm_results


#NAIVE BAYES RESULT
nb_mod <- textmodel_nb(dfm_tr,y = y_tr, distribution = "multinomial")

#predict NB use test set
nb_pred <- predict(nb_mod,newdata = dfm_te)

#evaluate NB
nb_result <- confusionMatrix(data = factor(nb_pred, levels = levels(y_te)),reference = y_te)

nb_result

#f1 score
# SVM
svm_f1 <- svm_results$byClass[, "F1"]

# Naive Bayes
nb_f1 <- nb_result$byClass[, "F1"]

# Macro F1
mean(replace(svm_f1, is.na(svm_f1), 0))

mean(replace(nb_f1, is.na(nb_f1), 0))

#___________________FINAL LABELLED DATASET
# Check number of posts
nrow(labelled_BPD)

# Check categories
table(labelled_BPD$Category)

# Check missing labels
sum(is.na(labelled_BPD$Category))

#Save final labels
writexl::write_xlsx(labelled_BPD, "BPD_final_labels.xlsx")


#---------------CROSS VALIDATION
# Use all 300 labelled posts
train_final <- labelled_BPD

# Convert categories into factors
y_final <- factor(train_final$Category)
corp_final <- corpus(train_final, text_field = "Text")
ndoc(corp_final)

#Pronouns to preserve
pronouns <- c(
  "i", "me", "my", "mine", "myself",
  "we", "us", "our", "ours", "ourselves",
  "he", "him", "his", "himself",
  "she", "her", "hers", "herself",
  "they", "them", "their", "theirs", "themselves")

#Remove other stopwords
custom_stopwords <- setdiff(
  stopwords("en"),
  pronouns)

# Tokenise
tok_final <- tokens(
  corp_final,
  remove_punct = TRUE,
  remove_symbols = TRUE,
  remove_numbers = TRUE,
  remove_url = TRUE
) |>
  tokens_tolower() |>
  tokens_remove(custom_stopwords)

#create DFM
dfm_final <- dfm(tok_final)

dim(dfm_final)

library(caret)
library(e1071)
library(Matrix)

set.seed(2025)

#Create stratified 5 fold cross validation
folds <- createFolds(y_final,k = 5,returnTrain = FALSE)

#Cost values to compare
cost_values <- c(0.01, 0.1, 1, 10, 100)

#Store results
cv_results <- data.frame()

for (cost_value in cost_values) {
  
  fold_accuracy <- numeric(length(folds))
  fold_f1 <- numeric(length(folds))
  
  for (i in seq_along(folds)) {
    
    # Training and validation indices
    val_idx <- folds[[i]]
    tr_idx <- setdiff(seq_len(nrow(dfm_final)), val_idx)
    
    # Fold-specific DFMs
    fold_tr <- dfm_final[tr_idx, ]
    fold_val <- dfm_final[val_idx, ]
    
    # Use training vocabulary only
    fold_tr <- dfm_trim(
      fold_tr,
      min_docfreq = 1
    )
    
    fold_val <- dfm_match(
      fold_val,
      features = featnames(fold_tr)
    )
    
    # Convert to sparse matrices
    counts_tr <- as(fold_tr, "dgCMatrix")
    counts_val <- as(fold_val, "dgCMatrix")
    
    # Calculate IDF using fold training data
    fold_df <- Matrix::colSums(counts_tr > 0)
    
    fold_idf <- log(
      (1 + nrow(counts_tr)) /
        (1 + fold_df)
    ) + 1
    
    # Apply TF-IDF
    x_fold_tr <- counts_tr %*%
      Matrix::Diagonal(x = fold_idf)
    
    x_fold_val <- counts_val %*%
      Matrix::Diagonal(x = fold_idf)
    
    # Train SVM
    model <- e1071::svm(
      x = x_fold_tr,
      y = y_final[tr_idx],
      kernel = "linear",
      type = "C-classification",
      cost = cost_value,
      scale = FALSE
    )
    
    # Predict validation fold
    predictions <- predict(
      model,
      newdata = x_fold_val
    )
    
    # Accuracy
    fold_accuracy[i] <- mean(
      predictions == y_final[val_idx]
    )
    
    # Macro F1
    cm <- table(
      factor(predictions, levels = levels(y_final)),
      factor(y_final[val_idx], levels = levels(y_final))
    )
    
    tp <- diag(cm)
    
    precision <- tp / pmax(rowSums(cm), 1)
    recall <- tp / pmax(colSums(cm), 1)
    
    f1 <- ifelse(
      precision + recall == 0,
      0,
      2 * precision * recall / (precision + recall)
    )
    
    fold_f1[i] <- mean(f1)
  }
  
  cv_results <- rbind(
    cv_results,
    data.frame(
      Cost = cost_value,
      Mean_Accuracy = mean(fold_accuracy),
      Mean_Macro_F1 = mean(fold_f1)
    )
  )
}

cv_results

best_cost <- cv_results$Cost[
  which.max(cv_results$Mean_Macro_F1)
]

best_cost

dim(dfm_final)

# Convert final DFM into sparse matrix
x_final_counts <- as(dfm_final, "dgCMatrix")

# Calculate document frequency
doc_freq_final <- Matrix::colSums(x_final_counts > 0)

# Calculate IDF using all 300 labelled posts
idf_final <- log(
  (1 + nrow(x_final_counts)) /
    (1 + doc_freq_final)
) + 1

# Apply TF-IDF
x_final <- x_final_counts %*%
  Matrix::Diagonal(x = idf_final)#change cost from 1 to best cost, 0.01
# Train final SVM using all 300 labelled posts

svm_final <- e1071::svm(
  x = x_final,
  y = y_final,
  kernel = "linear",
  type = "C-classification",
  cost = 0.01,
  scale = FALSE
)

svm_final


