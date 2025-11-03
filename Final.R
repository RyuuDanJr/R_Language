# ---- Load Breast Cancer Dataset ----
wbc <- read.csv("C:\\Coding_Stuff\\Homework Folder\\Final_Project\\breast_cancer.csv")

# View the first 3 rows to inspect structure
head(wbc, n=3)

# Remove unnecessary columns: ID column and an unnamed 33rd column (possibly index or empty)
remove_col_vec <- c(1,33)
wbc <- wbc[-remove_col_vec]

# Convert diagnosis labels:
# 'M' (Malignant) becomes 1, 'B' (Benign) becomes 0 — for binary classification
wbc$diagnosis <- ifelse(wbc$diagnosis == "M", 1, 0) 

# Ensure all columns are treated as numeric — needed for modeling and correlation analysis
list <- colnames(wbc)
for (col in list){
  as.numeric(wbc[[col]])  # note: this line doesn't assign, but ensures conversion (useful for checking)
}
all(sapply(wbc, is.numeric))  # confirms if all columns are numeric

# ---- Load and Clean Haberman Dataset ----
haberman <- read.csv("C:\\Coding_Stuff\\Homework Folder\\Final_Project\\haberman.csv")

# Inspect the first 10 rows
head(haberman, n=10)

# Rename columns to meaningful names
names(haberman) <- c("Age", "Year", "Nodes", "Survival")

# Convert Survival outcome: 1 becomes 1 (survived >5 years), 2 becomes 0 (did not)
haberman$Survival <- ifelse(haberman$Survival == 1, 1, 0)

# Summary statistics of both datasets for overview
summary(wbc)
summary(haberman)

# ---- Load Required Libraries ----
library(ggplot2)    # for visualization
library(nnet)       # for neural network modeling
library(dplyr)      # for data manipulation
library(reshape2)   # for reshaping data (used for heatmap)

# ---- Correlation Heatmap for WBC ----
# Ensure all columns are numeric
wbc[] <- lapply(wbc, function(x) as.numeric(as.character(x)))

# Compute correlation matrix (excluding target column 'diagnosis')
cor_wbc <- cor(wbc[, -1])

# Convert matrix to long format for ggplot heatmap
cor_wbc_melt <- melt(cor_wbc)

# Plot correlation heatmap to identify strongly correlated features
ggplot(data = cor_wbc_melt, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") +  # each cell as a tile
  scale_fill_gradient2(low = "blue", high = "red", 
                       mid = "white",  # color scale
                       midpoint = 0, limit = c(-1, 1), space = "Lab",
                       name = "Pearson\nCorrelation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, size = 9, hjust = 1),
        axis.text.y = element_text(size = 9)) +
  coord_fixed() +
  ggtitle("Heatmap of Feature Correlations – WBC Data")


# Interpretation:
# Highly correlated pairs (like radius_mean & area_worst) are redundant
# and could be removed to reduce multi-collinearity.

# ---- Repeat Heatmap for Haberman ----
# Ensure numeric types
haberman[] <- lapply(haberman, function(x) as.numeric(as.character(x)))

#Pairs to see the data in Haberman dataset
pairs(haberman)

# Correlation matrix using only predictors
cor_hab <- cor(haberman[, 1:3])

# Melt for plotting
cor_hab_melt <- melt(cor_hab)

# Plot heatmap
ggplot(data = cor_hab_melt, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white",
                       midpoint = 0, limit = c(-1, 1), space = "Lab",
                       name = "Pearson\nCorrelation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, 
                                   size = 12, hjust = 1),
        axis.text.y = element_text(size = 12)) +
  coord_fixed() +
  ggtitle("Heatmap of Feature Correlations – Haberman Data")
  Sys.sleep(.2)

# No strong correlations — all features in Haberman are 'useful'

  
  
  
# ---- Remove Redundant Features from WBC ----
head(wbc, n=2)

# Based on the heatmap, remove highly correlated features to avoid redundancy
redundancies <- c(4,5, 14,15, 22,23,24,25)
mod_wbc <- wbc[-redundancies]

# Confirm cleaner correlation structure
cor_mod_wbc <- cor(mod_wbc[, -1])
cor_mod_wbc_melt <- melt(cor_mod_wbc)

ggplot(data = cor_mod_wbc_melt, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white",
                       midpoint = 0, limit = c(-1, 1), space = "Lab",
                       name = "Pearson\nCorrelation") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, size = 9, hjust = 1),
        axis.text.y = element_text(size = 9)) +
  coord_fixed() +
  ggtitle("Heatmap of Feature Correlations – Modified WBC Data")




# ---- Feature vs. radius_mean Scatter plots ----
# Define the plotting function
plot_feature_vs_radius <- function(data, x_var, y_var) {
  p <- ggplot(data, aes(x = .data[[x_var]], y = .data[[y_var]],
                        color = factor(diagnosis))) +
    geom_point(alpha = 0.7) +
    geom_smooth(method = "lm", se = T, linetype = "dashed") +
    scale_color_manual(
      values = c("0" = "#23395B", "1" = "#A14D3A"),
      labels = c("Benign (0)", "Malignant (1)"),
      name = "diagnosis"
    ) +
    labs(title = paste(x_var, "vs", y_var),
         x = x_var, y = y_var) +
    theme_bw()
  
  print(p)
  Sys.sleep(0.3)  # pause 0.3 seconds to help with plot rendering
}



# Loop over features and call the function
new_list <- colnames(mod_wbc[-1])  # all features except diagnosis

for (feature in new_list) {
  if (feature != "radius_mean") {
    plot_feature_vs_radius(mod_wbc, "radius_mean", feature)
  }
}



# ---- Train/Test Split + Scaling (WBC) ----
set.seed(123)
index <- sample(1:nrow(mod_wbc), 0.7 * nrow(mod_wbc))
train_wbc <- mod_wbc[index, ]
test_wbc  <- mod_wbc[-index, ]

# Standardize features using training set stats (avoid data leakage!)
train_scaled <- scale(train_wbc[, 2:23])
train_means <- attr(train_scaled, "scaled:center")
train_sds   <- attr(train_scaled, "scaled:scale")

train_wbc[, 2:23] <- train_scaled
test_wbc[, 2:23] <- scale(test_wbc[, 2:23], 
                          center = train_means, scale = train_sds)

# ---- Train Neural Network (WBC) ----
# 5 hidden neurons, logistic output (for classification)
nn_model <- nnet(diagnosis ~ ., data = train_wbc, 
                 size = 5, maxit = 500, linout = FALSE)

# Predict probabilities on test set
pred_probs <- predict(nn_model, newdata = test_wbc[-1])
pred_class <- ifelse(pred_probs > 0.5, 1, 0)  # Convert to binary class

summary(pred_probs)  # Ensure no negative probabilities

# ---- Evaluation: WBC ----
actual <- mod_wbc[-index,]$diagnosis
conf_matrix <- table(Predicted = pred_class, Actual = actual)
print(conf_matrix)

# Compute performance metrics


# A table showing predicted vs actual classifications:
#            Actual
#          | 0 | 1
#       -----------
#   Pred 0 | TN| FN
#   Pred 1 | FP| TP

# TP = true positives (correctly predicted malignant)
# TN = true negatives (correctly predicted benign)
# FP = false positives (predicted cancer, but it's not)
# FN = false negatives (missed cancer!)

#  Metrics:
# - Accuracy  = (TP + TN) / all
# - Precision = TP / (TP + FP)   → Of the predicted positives, how many were correct?
# - Recall    = TP / (TP + FN)   → Of the actual positives, how many did we catch?
# - F1 Score  = Harmonic mean of precision and recall

# F1 is good when there's class imbalance.

TP <- conf_matrix["1", "1"]
TN <- conf_matrix["0", "0"]
FP <- conf_matrix["1", "0"]
FN <- conf_matrix["0", "1"]

accuracy  <- (TP + TN) / sum(conf_matrix)
precision <- TP / (TP + FP)
recall    <- TP / (TP + FN)
f1_score  <- 2 * (precision * recall) / (precision + recall)

# Print metrics
cat("Accuracy: ", round(accuracy, 4), "\n")
cat("Precision:", round(precision, 4), "\n")
cat("Recall:   ", round(recall, 4), "\n")
cat("F1 Score: ", round(f1_score, 4), "\n")

# ---- Train/Test Split + NN for Haberman ----
set.seed(42)
index2 <- sample(1:nrow(haberman), 0.7 * nrow(haberman))
train_hab <- haberman[index, ]
test_hab  <- haberman[-index, ]

# Standardize features
train_scaled2 <- scale(train_hab[, 1:3])
train_means2 <- attr(train_scaled2, "scaled:center")
train_sds2   <- attr(train_scaled2, "scaled:scale")

train_hab[, 1:3] <- train_scaled2
test_hab[, 1:3] <- scale(test_hab[, 1:3], center = 
                           train_means2, scale = train_sds2)

# Train neural net for survival prediction
nn_hab <- nnet(Survival ~ ., data = train_hab, 
               size = 5, maxit = 500, linout = FALSE)

# Predictions
pred_probs2 <- predict(nn_hab, newdata = test_hab[, 1:3])
pred_class2 <- ifelse(pred_probs2 > 0.5, 1, 0)

summary(pred_probs2)

# Evaluate Haberman model
actual2 <- haberman[-index2,]$Survival
conf_matrix2 <- table(Predicted = pred_class2, Actual = actual2)
print(conf_matrix2)

TP2 <- conf_matrix2["1", "1"]
TN2 <- conf_matrix2["0", "0"]
FP2 <- conf_matrix2["1", "0"]
FN2 <- conf_matrix2["0", "1"]

accuracy2  <- (TP2 + TN2) / sum(conf_matrix2)
precision2 <- TP2 / (TP2 + FP2)
recall2    <- TP2 / (TP2 + FN2)
f1_score2  <- 2 * (precision2 * recall2) / (precision2 + recall2)

cat("Accuracy:  ", round(accuracy2, 4), "\n")
cat("Precision: ", round(precision2, 4), "\n")
cat("Recall:    ", round(recall2, 4), "\n")
cat("F1 Score:  ", round(f1_score2, 4), "\n")

# ---- ROC + AUC Analysis ----
library(pROC)

# WBC ROC & AUC
roc_wbc <- roc(actual, as.vector(pred_probs))
plot(roc_wbc, col = "blue", main = "ROC Curve - Wisconsin Breast Cancer")
auc_wbc <- auc(roc_wbc)
legend("bottomright", legend = paste("AUC =", round(auc_wbc, 3)), col = "blue", lwd = 2)

# Haberman ROC & AUC
roc_hab <- roc(actual2, as.vector(pred_probs2))
plot(roc_hab, col = "darkred", main = "ROC Curve - Haberman Survival")
auc_hab <- auc(roc_hab)
legend("bottomright", legend = paste("AUC =", round(auc_hab, 3)), col = "darkred", lwd = 2)

# Combined ROC Plot
plot(roc_wbc, col = "blue", main = "ROC Curves: WBC vs Haberman")
lines(roc_hab, col = "darkred")
legend("bottomright", legend = c(
  paste("WBC AUC =", round(auc_wbc, 3)),
  paste("Haberman AUC =", round(auc_hab, 3))
), col = c("blue", "darkred"), lwd = 2)

# ROC = Receiver Operating Characteristic curve
# AUC = Area Under the Curve (measures overall classifier performance)
# The higher the AUC (closer to 1), the better the model at distinguishing classes






#---- Problems with the data ---- 




cat("==== Wisconsin Breast Cancer Dataset: Data Issues Report ====\n\n")

# 1. ID Column
cat("1. ID Column Is Not Useful\n",
" - Problem: The 'id' column is just a unique identifier.\n",
" - Why it's a problem: It adds no predictive value and may mislead the model.\n",
" - Example: Including 'id' in a regression will confuse the algorithm.\n\n")

# 2. Class Imbalance
cat("2. Class Imbalance\n",
" - Problem: The target 'diagnosis' is imbalanced.\n",
" - Why it's a problem: Models may favor the majority class (Benign).\n",
" - Example: Accuracy may look high, but recall for 'Malignant' could be poor.\n\n")
count <- table(mod_wbc$diagnosis)
cat("Adding to the point, there are 357 Benign samples to 212 Maligant. \n
So, Benign samples takes up about: ", round(357/sum(count),2), "%\n
of the data, while Maligant is about: ", 1-round(357/sum(count),2), "%\n
of the data. Which creates an imbalance. It's not too severe but \n
can ruin results. \n\n ")


# 3. Multicollinearity
cat("3. Multicollinearity\n",
" - Problem: Many features are highly correlated (e.g., radius_mean, area_mean).\n",
" - Why it's a problem: Causes unstable coefficients in linear models.\n",
" - Example: Regression may not converge or overfit due to redundant info.\n\n")

# 4. Feature Scale Differences
cat("4. Inconsistent Feature Scales\n",
" - Problem: Some features range from 0–1, others from 100–2500.\n",
" - Why it's a problem: Affects distance-based models like KNN or SVM.\n",
" - Example: K-means clusters may be biased toward high-magnitude features like area.\n\n")

# 5. Skewed Distributions
cat("5. Skewed Features\n",
" - Problem: Many features are right-skewed (long tail on the right).\n",
" - Why it's a problem: Violates assumptions of normality.\n",
" - Example: Linear regression or t-tests may produce incorrect results.\n\n")

# needed to apply the Skewness Function on a DF
library(e1071)

detect_skewness <- function(num_df) {
  
  # Apply skewness function to each numeric column
  #Note sapply condenses everything to a vector or matrix
  skew_vals <- sapply(num_df, skewness, na.rm = TRUE)
  
  # Categorize skewness
  skew_type <- sapply(skew_vals, function(x) {
    if (x > 0.5) {
      "Right"
    } else if (x < -0.5) {
      "Left"
    } else {
      "None"
    }
  })
  
  # Return as data frame
  result <- data.frame(
    Feature = names(skew_vals),
    Skewness = round(skew_vals, 3),
    Skew_Type = skew_type,
    row.names = NULL
  )
  
  return(result)
}


# Note, if you didn't want to use the skewness function
# Just check if the mean >,~,< median, then it'll tell you the skewness
detect_skewness(mod_wbc[-1])


cat("The Problem with skewness is that we're misrepresenting the \n ",
"average or the mean for these Breast Cancer \n",
"variables-- meaning our model will also do the same. \n",
"The main problem with skewness is that predictions or\n",
"regressions will be 'favored' towards the skewness.\n",
"For instance, our model will do a great job seeking out\n",
"the most severe traits in that people's illness, which is great;\n",
"but the person with less severe traits might go wrongly diagnosised.\n",
"This might cause a lot more False Negatives-- which is really damaging.\n\n
" )

# 6. Redundant Feature Groups
cat("6. Redundancy in Features\n",
" - Problem: Each measurement appears as mean, SE, and worst.\n",
" - Why it's a problem: May introduce noise or overfitting.\n",
" - Example: radius_mean, radius_se, and radius_worst may not all be needed.\n\n")

# 7. No Missing Values – But Still Validate
cat("7. Missing Value Check\n",
" - Problem: Even if missing values are rare, they must be checked.\n",
" - Why it's a problem: Unnoticed NAs may silently drop rows or cause errors.\n",
" - Example: mean(wbc$radius_mean) may return NA if NAs are present.\n\n")

# 8. Factor vs. Numeric Target
cat("8. Target Encoding Issues\n",
" - Problem: The 'diagnosis' column is a character or factor.\n",
" - Why it's a problem: Some models require numeric input.\n",
" - Example: glm() for logistic regression needs 0/1 instead of 'M'/'B'.\n\n")





cat("==== Haberman's Survival Dataset: Data Issues Report ====\n\n")

# 1. Imbalanced Target Variable
cat("1. Class Imbalance\n",
" - Problem: 'Survival_Status' is imbalanced (~74% survived).\n",
" - Why it's a problem: Models may favor majority class (survivors).\n",
" - Example: A naive model always predicting 'Survived' would be ~74% accurate.\n\n")

# 2. Small Dataset Size
cat("2. Small Dataset\n",
" - Problem: Only 306 rows with 3 features.\n",
" - Why it's a problem: Increases risk of overfitting and limits model complexity.\n",
" - Example: Complex models like random forest or neural networks may overfit badly.\n\n")

# 3. No Feature Scaling
cat("3. Inconsistent Feature Scales\n",
" - Problem: 'Age', 'Year', and 'Nodes' are on different numeric scales.\n",
" - Why it's a problem: Models like kNN or SVM will give more weight to large-scale features.\n",
" - Example: 'Nodes' ranges up to 50+, while 'Year' ranges just over 11 years (1958–1969).\n\n")

# 4. Raw Year Feature
cat("4. Year Column Not Transformed\n",
" - Problem: 'Year' is treated as a continuous variable from 1958–1969.\n",
" - Why it's a problem: Its meaning is relative, not absolute.\n",
" - Example: A patient from 1958 and one from 1969 will be seen as 
  11 years apart, even if outcome difference isn't linear.\n\n")

# 5. Skewed 'Nodes' Distribution
cat("5. Skewed Nodes Feature\n",
" - Problem: Most values are near 0, with a few very large numbers (20–50+).\n",
" - Why it's a problem: Causes right skew, which can distort linear models.\n",
" - Example: Mean nodes will be much higher than median; use log(Nodes + 1) to reduce skew.\n\n")

detect_skewness(haberman)

# 6. No Feature Engineering
cat("6. Lack of Derived Features\n",
" - Problem: Dataset contains only raw columns — Age, Year, Nodes.\n",
" - Why it's a problem: Limits pattern discovery and model power.\n",
" - Example: Binning age into 30–40, 40–50 groups could reveal non-linear trends.\n\n")

# 7. Confusing Label Encoding
cat("7. Poor Label Semantics\n",
" - Problem: 'Survival_Status' is labeled as 1 = Survived, 2 = Died.\n",
" - Why it's a problem: Higher number = worse outcome, which is counterintuitive.\n",
" - Example: Model interpretability is hurt. Consider re-encoding: 1 → 1 (Survived), 2 → 0 (Died).\n\n")

# 8. No Time-to-Event Information
cat("8. Not True Survival Data\n",
" - Problem: Dataset lacks 'time' or 'censoring' variables.\n",
" - Why it's a problem: Can't apply real survival analysis techniques like Kaplan-Meier or Cox regression.\n",
" - Example: You're limited to classification models instead of time-based models.\n\n")


# Notes on Cox Ph and Kaplan-Meier Estimators


# ===============================================================
# Kaplan-Meier Estimator
# ===============================================================
# - Purpose: Estimate survival probability over time.
# - Method: Non-parametric — calculates probability of surviving 
#   past certain time points based on observed data.
# - Handles: Censored data (patients who are lost or survive beyond study)
# - Output: Survival curve showing probability of survival over time.
#
# Example:
#   survfit(Surv(time, status) ~ 1, data = df)
#   plot(survfit(...))  # Survival probability curve
#
# - Use When:
#   to describe survival distribution.
#   Not ideal for adjusting co-variates (like age, treatment, etc.)
# ===============================================================


# ===============================================================
# Cox Proportional Hazards Model (Cox PH)
# ===============================================================
# - Purpose: Model how predictors (age, treatment, etc.) affect survival.
# - Method: Semi-parametric regression model.
# - Key Assumption: The **hazard ratios are proportional over time**.
# (i.e., risk of death stays consistently higher/lower between groups)
# - Output: Hazard ratios (HR) for co-variates
#
# Example:
#   coxph(Surv(time, status) ~ age + treatment + nodes, data = df)
#
# - Interpretation:
#   HR > 1 → Higher risk (e.g., HR = 1.5 = 50% more likely to fail)
#   HR < 1 → Lower risk (e.g., HR = 0.7 = 30% lower risk)
#
# - Use When:
#  want to analyze the effect of variables on survival time.
#  time-to-event data with censoring.
# ===============================================================




