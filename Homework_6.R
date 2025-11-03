                          #### Homework 6 - Week 7 ####

library(tidyverse)

                          
                          
# Part A load Dataset 
admission <- read.csv("C:\\Coding_Stuff\\Homework Folder\\Homework 6\\Admission_Predict.csv")


head(admission)





# Part B Create a binary admission outcome named Admit
# Clean admission

remove_col_vec <- c(1,9)
admission$Admit <- ifelse(admission$Chance.of.Admit > .75, 1, 0)
admission <- admission[-remove_col_vec]
head(admission, n=29)


# Part C  Perform Exploratory Data Analysis

# Summary statistics
summary(admission)

# Pairwise plots
pairs(admission[, c("GRE.Score", "TOEFL.Score", "CGPA", "Research")], col = admission$Admit + 1)

library(ggplot2)

# GRE Score vs CGPA
ggplot(admission, aes(x = GRE.Score, y = CGPA, color = factor(Admit))) +
  geom_point(alpha = 0.7, size = 2) +
  labs(title = "GRE Score vs CGPA by Admission", color = "Admit") +
  theme_minimal()

# TOEFL Score vs CGPA
ggplot(admission, aes(x = TOEFL.Score, y = CGPA, color = factor(Admit))) +
  geom_point(alpha = 0.7, size = 2) +
  labs(title = "TOEFL Score vs CGPA by Admission", color = "Admit") +
  theme_minimal()

# Research vs CGPA 
ggplot(admission, aes(x = factor(Research), y = CGPA, color = factor(Admit))) +
  geom_jitter(width = 0.2, height = 0, size = 2, alpha = 0.7) +
  labs(title = "Research Experience vs CGPA by Admission", x = "Research", color = "Admit") +
  theme_minimal()







# Part D Fitting a Logistic Model
# Logistic Model


model <- glm(Admit ~ GRE.Score+ 
            TOEFL.Score+CGPA + Research, data = admission, family = binomial)


model_summary <-summary(model)

model_summary


# Part E Model Coefficient Interpretation

cat("CGPA is very significance, so essentially, if you have a good CGPA score
, then your chance to get admitted is greatly increased. \n\n")

cat("Research has a weak significance, so essentially, it has marginal
impact on your chances to get admitted. \n\n")

cat("TOEFL isn't significance at all, so essentially, it has little to no
    impact on your chances to get admitted. \n\n")

cat("GRE isn't significance at all, so essentially, it has little to no
    impact on your chances to get admitted. \n\n")

cat("So it seems like Research and CGPA are the best predictors,
    while GRE and TOEFL are the bad and worst predictors. \n\n")



CGPA_odds <- exp(model_summary$coefficients["CGPA", "Estimate"])
Research_odds <- exp(model_summary$coefficients["Research", "Estimate"])


cat("For instance your admission chances increases by: ", CGPA_odds, "%\n",
"if you have a good CGPA score. \n\n",
"And your admission chances increases again by: ", Research_odds, "%\n",
"if you have some research experience. \n\n")

cat("Basically have a great CGPA and you'll most likely get accepted. \n\n")




# Part F Predict Admission Probabilities 
# Predict probabilities
admission$pred_prob <- predict(model, type = "response")

# Classify using 0.5 threshold
admission$pred_admit <- ifelse(admission$pred_prob >= 0.5, 1, 0)

head(admission, n=50)




# Part G Evaluate Model Performance using a Confusion Matrix
predict_values = admission$pred_admit
actual_values = admission$Admit

conf_matrix <- table(Predicted = predict_values
                     , Actual= actual_values)
print(conf_matrix)

TP <- conf_matrix["1", "1"]
TN <- conf_matrix["0", "0"]
FP <- conf_matrix["1", "0"]
FN <- conf_matrix["0", "1"]

accuracy <- (TP + TN)/ sum(conf_matrix)
precision <- TP / (TP + FP)
recall    <- TP / (TP + FN)
f1_score  <- 2 * (precision * recall) / (precision + recall)


cat("The accuracy is : ", round(accuracy,4), "\n",
    "The precision is : ", round(precision,4), "\n",
    "The recall is : ", round(recall,4), "\n",
    "The f1_score is : ", round(f1_score,4), "\n\n")
