
                    ###### Midterm Project ######


                        #### Problem 1 ####


# Generate 1000 random values from a normal distribution
set.seed(123)  # for reproducibility
random_values <- rnorm(1000)

# Plot a histogram

hist(random_values,
     breaks = 30,  # number of bins
     col = "skyblue",
     main = "Histogram of 1000 Random Normal Values",
     xlab = "Value",
     ylab = "Frequency")

cat("The numbers distributed are approximately normal \n",
    "Note if we took the sample --> inf, \n",
    "then it'll paint a perfect bell curve. \n")
    




                      #### Problem 2 ####

# Install required packages if not already installed
if (!require("mlbench")) install.packages("mlbench", dependencies = TRUE)
if (!require("pROC")) install.packages("pROC", dependencies = TRUE)
if (!require("ggplot2")) install.packages("ggplot2", dependencies = TRUE)

# library needed to visualize ROC
library(pROC)
library(ggplot2)

#for importing Breast Cancer data 
library(mlbench)

# Loads data set
  # Note this Kaggle Breast Cancer Data set is Famous
    # Therefore R has it as a common data set we can load
    # Or can be loaded in via csv

data(BreastCancer)
bc <- BreastCancer
head(bc, n= 20)

# Data cleaning

bc <- bc[, -1]             # Remove ID column
bc <- na.omit(bc)          # Remove rows with missing values

# Convert features to numeric
  # Doesn't include the 10 column

for (col in names(bc)[-10]) {
  bc[[col]] <- as.numeric(as.character(bc[[col]]))
}

# Convert Class to binary numeric: malignant=1, benign=0

bc$Class <- ifelse(bc$Class == "malignant", 1, 0)

# Fit logistic regression model
  # Note Class ~ . means compared Class to every feature

model <- glm(Class ~ ., data = bc, family = binomial)

# Summary

summary(model)


# Predict probabilities

pred_probs <- predict(model, type = "response")
pred_class <- ifelse(pred_probs > 0.5, 1, 0)

# Confusion matrix and accuracy
# A confusion matrix tells us T/F Positives, T/F Negatives 

conf_matrix <- table(Predicted = pred_class, Actual = bc$Class)
print(conf_matrix)
accuracy <- mean(pred_class == bc$Class)
cat("Accuracy:", round(accuracy * 100, 2),"%", "\n")

# --- PLOTS ROC Curve ---
roc_obj <- roc(bc$Class, pred_probs)

plot(roc_obj, main = "ROC Curve for Logistic Regression",
     col = "blue", lwd = 2)

# Note: if AUC is closer to 1,
  # then the better the accuracy

cat("AUC:", round(auc(roc_obj), 3), "\n")


# Conclusion of Problem 2
  
cat("As we can see from the AUC score \n",
 "and the confusion matrix. This data set \n",
 "is really good for predicting breast cancer. \n",
 "Nonetheless, using a Logistic Regression Model \n",
 "was very effective, simple, and interpretable. \n",
 "Furthermore, to get even better overall results, \n",
 "using the entire 30 feature dataframe is probably required. \n",
 "And we'll have to use an unsupervised algorithm, \n",
 "so new data doesn't derail the model horribly. \n",
 "But as shown here, even with a simplified data set, \n",
 "the supervised regression model still did well. \n")


                    #####     Problem 3      #####


                       ####     Part A     ####
                
      
#  Load the data set (built-in to R)
data(iris)
# Display the first 10 observations
head(iris, 10)


                      ####     Part B     ####

#  Basic scatter plot

plot(iris$Sepal.Length, iris$Sepal.Width,
     col = iris$Species,
     pch = 19, #plots solid circles
     xlab = "Sepal Length (cm)",
     ylab = "Sepal Width (cm)",
     main = "Sepal Length vs Sepal Width by Species")
legend("topright", legend = levels(iris$Species),
       col = 1:3, pch = 19)

            
                      ####   Part C   ####

# Split the data set by species

iris_setosa <- subset(iris, Species == "setosa")
iris_versicolor <- subset(iris, Species == "versicolor")
iris_virginica <- subset(iris, Species == "virginica")

# Fit linear models
model_setosa <- lm(Sepal.Width ~ Sepal.Length, data = iris_setosa)
model_versicolor <- lm(Sepal.Width ~ Sepal.Length, data = iris_versicolor)
model_virginica <- lm(Sepal.Width ~ Sepal.Length, data = iris_virginica)



                   ####     Part D     ####


# Regression coefficients
coef(model_setosa)
coef(model_versicolor)
coef(model_virginica)




                ####      Part E       ####


# Set up plot layout
par(mfrow = c(1, 3))  # 1 row, 3 columns

# Setosa plot
plot(iris_setosa$Sepal.Length, iris_setosa$Sepal.Width,
     main = "Setosa",
     xlab = "Sepal Length", ylab = "Sepal Width", pch = 19, col = "blue")
abline(model_setosa, col = "red", lwd = 2)

# Versicolor plot
plot(iris_versicolor$Sepal.Length, iris_versicolor$Sepal.Width,
     main = "Versicolor",
     xlab = "Sepal Length", ylab = "Sepal Width", pch = 19, col = "green")
abline(model_versicolor, col = "red", lwd = 2)

# Virginica plot
plot(iris_virginica$Sepal.Length, iris_virginica$Sepal.Width,
     main = "Virginica",
     xlab = "Sepal Length", ylab = "Sepal Width", pch = 19, col = "purple")
abline(model_virginica, col = "red", lwd = 2)




                  ##### Problem 4 #####

               ####     Part A     ####


# Investigate the 'mtcars' data set
    # Also another Famous ML data set

cat("Dataset: mtcars (Motor Trend Car Road Tests)\n",
    "--------------------------------------------\n",
    "Key Features:\n",
    "- 32 observations of cars (1973–74 models)\n",
    "- Variables include:\n",
    "    • mpg: Miles per gallon (fuel efficiency) \n",
    "    • wt: Weight (in 1,000 lbs) \n",
    "    • hp: Gross horsepower\n",
    "    • cyl: Number of cylinders\n",
    "- Suitable for simple linear regression:\n",
    "    • Continuous response and predictor\n",
    "    • Easy to interpret\n",
    "    • Clear negative linear relationship:
    heavier cars tend to have lower mpg\n\n")





             ####     Part B     ####

# Load the data set and show the first 20 rows


data(mtcars)         # Load built-in data set
head(mtcars, 20)     # Display first 20 rows

              
          ####      Part C     ####


# Fit a simple linear regression model

model <- lm(mpg ~ wt, data = mtcars)  # Predict mpg from car weight

              
        ####      Part D     ####


#  Retrieve regression coefficients

coef(model)  # Show intercept and slope
        

       ####    Part E    ####

# Create scatter plot with regression line

library(ggplot2)

ggplot(mtcars, aes(x = wt, y = mpg)) +
  geom_point(aes(color = factor(cyl)), size = 3) +  # Map cylinders to color
  geom_abline(intercept = coef(model)[1], 
              slope = coef(model)[2], color = "red", linewidth= 1.2)+
  labs(title = "MPG vs Weight",
       x = "Car Weight (1000 lbs)",
       y = "Miles Per Gallon",
       color = "Cylinders") +
  theme_minimal()
