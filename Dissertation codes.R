df <- read.csv("~/Desktop/chatgpt_runs.csv", stringsAsFactors = FALSE)
head(df)
colnames(df)
df$text
nrow(df)
df$ChatGPT_Label <- NA
api_key <- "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"
library(httr)
library(jsonlite)

classify_post <- function(post_text) {
  
  url <- "https://api.openai.com/v1/chat/completions"
  
  res <- POST(
    url,
    add_headers(
      "Authorization" = paste("Bearer", api_key)
    ),
    content_type_json(),
    body = list(
      model = "gpt-4o-mini",
      messages = list(
        list(role = "system", content = "You classify suicide-related text."),
        list(role = "user", content = paste(
          "Classify into ONE category:",
          "1",
          "2",
          "3",
          "4",
          "5",
          "6",
          "\nText:", post_text
        ))
      )
    ),
    encode = "json"
  )
  
  # If error → print it
  if (status_code(res) != 200) {
    print(content(res, "text"))
    return("ERROR")
  }
  
  parsed <- content(res, "parsed", simplifyVector = TRUE)
  
  return(parsed$choices$message$content)
}
classify_post("I feel like I can't go on anymore")

}


for (i in 1:nrow(df)) {
  
  print(paste("Processing", i))
  
  df$ChatGPT_Label[i] <- classify_post(df$text[i])
  
  Sys.sleep(1)
}
write.csv(df, "chatgpt_results20.csv", row.names = FALSE)





for (j in 1:10) {
  df[[paste0("ChatGPT_Run", j)]] <- NA
}
for (j in 1:10) {
  
  print(paste("Starting Run", j))
  
  for (i in 1:nrow(df)) {
    
    print(paste("Run", j, "- Post", i))
    
    df[[paste0("ChatGPT_Run", j)]][i] <- classify_post(df$text[i])
    
    Sys.sleep(1)  # IMPORTANT (avoid API rate limits)
  }
}
write.csv(df, "chatgpt_20_runs.csv", row.names = FALSE)
variability <- apply(df[, grep("ChatGPT_Run", colnames(df))], 1, function(x) length(unique(x)))

table(variability)
df[variability > 1, c("text", "ChatGPT_Run1", "ChatGPT_Run2", "ChatGPT_Run3")]



library(dplyr)
library(readr)

# No folder path needed
file_list <- paste0("chatgpt_results", 1:20, ".csv")

merged_data <- read_csv(file_list[1]) %>%
  rename(ChatGPT_Label1 = ChatGPT_Label)

for (i in 2:20) {
  
  temp_data <- read_csv(file_list[i]) %>%
    rename(!!paste0("ChatGPT_Label", i) := ChatGPT_Label)
  
  merged_data <- merged_data %>%
    left_join(temp_data, by = c("text", "R_Label", "Human_Label"))
}

write_csv(merged_data, "merged_chatgpt_labels.csv")

library(irr)

analyze_gpt_variability <- function(df) {
  
  # Select GPT columns
  gpt_data <- df[, paste0("ChatGPT_Label", 1:20)]
  
  # ---- 1. Fleiss' Kappa ----
  kappa <- kappam.fleiss(gpt_data)
  
  # ---- 2. Variability ----
  variability <- apply(gpt_data, 1, function(x) length(unique(x)))
  mean_variability <- mean(variability)
  variability_table <- table(variability)
  
  # ---- 3. Perfect agreement ----
  perfect_consistency <- mean(variability == 1) * 100
  
  # ---- 4. Majority agreement ----
  majority_agreement <- apply(gpt_data, 1, function(x) max(table(x)))
  mean_majority <- mean(majority_agreement)
  full_agreement <- mean(majority_agreement == 20) * 100
  
  # ---- Output ----
  list(
    Fleiss_Kappa = kappa,
    Variability_Table = variability_table,
    Mean_Variability = mean_variability,
    Perfect_Consistency_Percent = perfect_consistency,
    Mean_Majority_Agreement = mean_majority,
    Full_Agreement_Percent = full_agreement
  )
}
install.packages("lpSolve")
yes
install.packages("irr")   # optional but safe
yes
library(irr)
install.packages("lpSolve", type = "binary")
install.packages("lpSolve", dependencies = TRUE)
yes
results_one_by_one <- analyze_gpt_variability(one_by_one)
results_one_time   <- analyze_gpt_variability(one_time)

library(irr)

analyze_gpt_variability <- function(df) {
  

  )
}

library(irr)

analyze_gpt_variability <- function(df) {
  
  # ---- 1. Select columns safely ----
  cols <- paste0("ChatGPT_Label", 1:20)
  
  # Check if all columns exist
  if(!all(cols %in% colnames(df))) {
    stop("Some ChatGPT_Label columns are missing!")
  }
  
  gpt_data <- df[, cols]
  
  # ---- 2. Convert to factors (VERY IMPORTANT) ----
  gpt_data[] <- lapply(gpt_data, function(x) as.factor(trimws(x)))
  
  # ---- 3. Remove rows with NA (kappa can't handle them) ----
  gpt_data <- na.omit(gpt_data)
  
  # ---- 4. Fleiss' Kappa ----
  kappa <- kappam.fleiss(gpt_data)
  
  # ---- 5. Variability ----
  variability <- apply(gpt_data, 1, function(x) length(unique(x)))
  mean_variability <- mean(variability)
  variability_table <- table(variability)
  
  # ---- 6. Perfect agreement ----
  perfect_consistency <- mean(variability == 1) * 100
  
  # ---- 7. Majority agreement ----
  majority_agreement <- apply(gpt_data, 1, function(x) max(table(x)))
  mean_majority <- mean(majority_agreement)
  full_agreement <- mean(majority_agreement == 20) * 100
  
  # ---- 8. Output ----
  return(list(
    Fleiss_Kappa = kappa$value,
    Variability_Table = variability_table,
    Mean_Variability = mean_variability,
    Perfect_Consistency_Percent = perfect_consistency,
    Mean_Majority_Agreement = mean_majority,
    Full_Agreement_Percent = full_agreement
  ))
}

colnames(one_by_one)
ls()
head(merged_data)
one_by_one <- merged_data[merged_data$method == "one_by_one", ]
one_time   <- merged_data[merged_data$method == "one_time", ]

data <- read.csv("one_by_one.csv")
gpt_cols <- grep("ChatGPT_Label", colnames(data), value = TRUE)

gpt_data <- data[, gpt_cols]
head(gpt_data)
ncol(gpt_data)   # should be 20 (or however many runs you have)
gpt_data[] <- lapply(gpt_data, function(x) as.factor(trimws(x)))
gpt_data <- na.omit(gpt_data)
library(irr)

kappa_result <- kappam.fleiss(gpt_data)
kappa_result
variability <- apply(gpt_data, 1, function(x) length(unique(x)))

table(variability)
mean(variability)
mean(variability == 1) * 100
majority_agreement <- apply(gpt_data, 1, function(x) max(table(x)))

mean(majority_agreement)
mean(majority_agreement == ncol(gpt_data)) * 100

gpt_cols <- grep("ChatGPT_Label", colnames(data), value = TRUE)

gpt_data <- data[, gpt_cols]

# Clean
gpt_data[] <- lapply(gpt_data, function(x) as.factor(trimws(x)))

# Majority label
data$GPT_majority <- apply(gpt_data, 1, function(x) {
  names(sort(table(x), decreasing = TRUE)[1])
})
colnames(data)
data$GPT_majority  <- as.factor(trimws(data$GPT_majority))
data$Human_label   <- as.factor(trimws(data$Human_Label))
data$R_label       <- as.factor(trimws(data$R_Label))
mean(data$GPT_majority == data$Human_Label) * 100
table(data$GPT_majority, data$Human_Label)
library(irr)

kappa2(data[, c("GPT_majority", "Human_Label")])
mean(data$GPT_majority == data$R_Label) * 100

table(data$GPT_majority, data$R_Label)

kappa2(data[, c("GPT_majority", "R_Label")])
mean(data$Human_label == data$R_Label) * 100

kappa2(data[, c("Human_label", "R_Label")])
data <- read.csv("chatgpt_runs.csv", stringsAsFactors = FALSE)

# Check columns
colnames(data)
str(data)
# Clean human and rule-based
data$Human_Label <- tolower(trimws(data$Human_Label))
data$R_Label <- tolower(trimws(data$R_Label))

# Get ChatGPT columns
gpt_cols <- grep("ChatGPT_Run", colnames(data), value = TRUE)

# Clean all GPT runs
data[gpt_cols] <- lapply(data[gpt_cols], function(x) tolower(trimws(x)))
get_mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

data$GPT_Final <- apply(data[, gpt_cols], 1, get_mode)
table(data$GPT_Final)
head(data[, c("Human_Label", "R_Label", "GPT_Final")])

recode_labels <- function(x) {
  x <- as.numeric(x)
  ifelse(x %in% c(5,6), NA, x)
}

data$Human_recoded <- recode_labels(data$Human_Label)
data$R_recoded <- recode_labels(data$R_Label)
data$GPT_recoded <- as.numeric(data$GPT_Final)

sum(is.na(data$Human_recoded))
sum(is.na(data$R_recoded))
sum(is.na(data$GPT_recoded))
data_r <- data[!is.na(data$Human_recoded) & !is.na(data$R_recoded), ]
data_gpt <- data[!is.na(data$Human_recoded) & !is.na(data$GPT_recoded), ]
# Rule-based accuracy
mean(data_r$R_recoded == data_r$Human_recoded)

# GPT accuracy
mean(data_gpt$GPT_recoded == data_gpt$Human_recoded)
# Rule-based
table(data_r$Human_recoded, data_r$R_recoded)

# GPT
table(data_gpt$Human_recoded, data_gpt$GPT_recoded)
library(irr)

kappa2(data_r[, c("Human_recoded", "R_recoded")])
kappa2(data_gpt[, c("Human_recoded", "GPT_recoded")])

conf_mat <- table(data_gpt$Human_recoded, data_gpt$GPT_recoded)
conf_mat
Po <- sum(diag(conf_mat)) / sum(conf_mat)
Po
# Row sums (human)
row_totals <- rowSums(conf_mat)

# Column sums (GPT)
col_totals <- colSums(conf_mat)

# Total
N <- sum(conf_mat)

# Expected agreement
Pe <- sum((row_totals * col_totals)) / (N^2)
Pe
kappa <- (Po - Pe) / (1 - Pe)
kappa
conf_mat_r <- table(data_r$Human_recoded, data_r$R_recoded)

Po_r <- sum(diag(conf_mat_r)) / sum(conf_mat_r)

row_totals_r <- rowSums(conf_mat_r)
col_totals_r <- colSums(conf_mat_r)
N_r <- sum(conf_mat_r)

Pe_r <- sum((row_totals_r * col_totals_r)) / (N_r^2)

kappa_r <- (Po_r - Pe_r) / (1 - Pe_r)

kappa_r

# Convert to proportions
conf_mat <- table(data_gpt$Human_recoded, data_gpt$GPT_recoded)

N <- sum(conf_mat)

# Observed agreement
Po <- sum(diag(conf_mat)) / N

# Row and column proportions
row_prop <- rowSums(conf_mat) / N
col_prop <- colSums(conf_mat) / N

# Expected agreement (correct way)
Pe <- sum(row_prop * col_prop)

# Kappa
kappa <- (Po - Pe) / (1 - Pe)

Po
Pe
kappa
conf_mat <- table(
  factor(data_gpt$Human_recoded, levels = c(1,2,3)),
  factor(data_gpt$GPT_recoded, levels = c(1,2,3))
)

conf_mat
N <- sum(conf_mat)

# Observed agreement
Po <- sum(diag(conf_mat)) / N

# Row and column proportions
row_prop <- rowSums(conf_mat) / N
col_prop <- colSums(conf_mat) / N

# Expected agreement (now correct)
Pe <- sum(row_prop * col_prop)

# Kappa
kappa <- (Po - Pe) / (1 - Pe)

Po
Pe
kappa
conf_mat_r <- table(
  factor(data_r$Human_recoded, levels = c(1,2,3)),
  factor(data_r$R_recoded, levels = c(1,2,3))
)

N_r <- sum(conf_mat_r)

Po_r <- sum(diag(conf_mat_r)) / N_r

row_prop_r <- rowSums(conf_mat_r) / N_r
col_prop_r <- colSums(conf_mat_r) / N_r

Pe_r <- sum(row_prop_r * col_prop_r)

kappa_r <- (Po_r - Pe_r) / (1 - Pe_r)

Po_r
Pe_r
kappa_r

# Number of unique labels across 20 runs
data$gpt_variability <- apply(data[, gpt_cols], 1, function(x) length(unique(x)))

# Check distribution
table(data$gpt_variability)
data$gpt_consistent <- ifelse(data$gpt_variability == 1, 1, 0)

table(data$gpt_consistent)
mean(data$gpt_consistent)

# Rows where GPT gave 3+ different answers
high_var <- data[data$gpt_variability >= 3, ]

nrow(high_var)
# Add correctness column
data$gpt_correct <- ifelse(data$GPT_recoded == data$Human_recoded, 1, 0)

# Compare accuracy when consistent vs inconsistent
table(data$gpt_consistent, data$gpt_correct)

# Mean accuracy by consistency
aggregate(gpt_correct ~ gpt_consistent, data = data, mean)
aggregate(gpt_variability ~ Human_recoded, data = data, mean)
aggregate(gpt_correct ~ gpt_consistent, data = data, mean)

# Create empty matrix
n <- length(gpt_cols)
agreement_matrix <- matrix(NA, n, n)

colnames(agreement_matrix) <- gpt_cols
rownames(agreement_matrix) <- gpt_cols

# Fill matrix
for(i in 1:n){
  for(j in 1:n){
    agreement_matrix[i,j] <- mean(data[[gpt_cols[i]]] == data[[gpt_cols[j]]])
  }
}

agreement_matrix
mean(agreement_matrix[upper.tri(agreement_matrix)])
rowMeans(agreement_matrix)
# Count category frequencies per row
library(dplyr)

gpt_numeric <- data[, gpt_cols]

# Function to compute agreement per row
agreement_per_row <- apply(gpt_numeric, 1, function(x) {
  tab <- table(x)
  sum(tab * (tab - 1)) / (length(x) * (length(x) - 1))
})

# Average agreement
mean(agreement_per_row)

data <- read.csv("one_time.csv", stringsAsFactors = FALSE)
install.packages("caret", dependencies = TRUE)
no
no
# Confusion matrix

table(data$Human_Label, data$ChatGPT_Label1)
unique(data$Human_Label)
unique(data$ChatGPT_Label1)
for(i in 1:20){
  print(table(data$Human_Label, data[[paste0("ChatGPT_Label", i)]]))
}

for(i in 1:20){
  cm <- table(data$Human_Label, data[[paste0("ChatGPT_Label", i)]])
  print(cm)
}
for(i in 1:20){
  cat("\n--- ChatGPT_Label", i, "---\n")
  print(table(data$Human_Label, data[[paste0("ChatGPT_Label", i)]]))
}

results <- data.frame()

for(i in 1:20){
  
  # Create confusion matrix
  cm <- table(data$Human_Label, data[[paste0("ChatGPT_Label", i)]])
  
  # Calculate accuracy
  accuracy <- sum(diag(cm)) / sum(cm)
  
  # Store results
  results <- rbind(results, data.frame(
    Model = paste0("ChatGPT_Label", i),
    Accuracy = accuracy
  ))
}

# View results
results
cm_list <- list()

for(i in 1:20){
  cm_list[[i]] <- table(data$Human_Label, data[[paste0("ChatGPT_Label", i)]])
}
cm_list[[1]]
cm_list[[2]]
mean(results$Accuracy)
sd(results$Accuracy)

table(data$R_Label, data$ChatGPT_Label1)
cm <- table(data$R_Label, data$ChatGPT_Label1)
accuracy <- sum(diag(cm)) / sum(cm)
accuracy

results_rb_vs_gpt <- data.frame()

for(i in 1:20){
  
  cm <- table(data$R_Label, data[[paste0("ChatGPT_Label", i)]])
  
  accuracy <- sum(diag(cm)) / sum(cm)
  
  results_rb_vs_gpt <- rbind(results_rb_vs_gpt, data.frame(
    Model = paste0("ChatGPT_Label", i),
    Accuracy = accuracy
  ))
}

results_rb_vs_gpt
mean(results_rb_vs_gpt$Accuracy)
sd(results_rb_vs_gpt$Accuracy)

summary_table <- data.frame(
  Comparison = c(
    "Human vs Rule-based",
    "Human vs ChatGPT",
    "Human vs ChatGPT",
    "ChatGPT vs Rule-based",
    "ChatGPT vs Rule-based"
  ),
  Condition = c(
    "-",
    "One-time",
    "One-by-one",
    "One-time",
    "One-by-one"
  ),
  Accuracy = c(
    0.22,
    0.28,
    0.16,
    0.166,
    0.236
  ),
  Kappa = c(
    0.10,
    0.133,
    0.013,
    0.083,
    -0.036
  )
)

summary_table

