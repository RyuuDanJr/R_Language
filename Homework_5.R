                          ##### Execrise 21.1 #####

                          
                          
      #### Doing all problems that talk about Nuclear DataSet ####


                    #### Key Statistical Ideas ####

# R^2 explains the correlation between your variables
  # Higher the R^2, the better the model is
  # Lower the R^2, the worse the model is
                          
                          
# Coefficient Significance is a fancy way of saying
  # which variable is meaningful
    # Is Significant, we need to consider that variable in our calculations
      # Not Significant, we can exclude it
                          
                          
# Note Confidence Interval is just a fancy way of saying
  # higher and lower bound for data values
    # 95% of data falls in this bound/range
    # Note: It doesn't have to be 95%
     # depends on your situation
      # Could be {85, 90, 95, 97, 99} percents
        # Note most things you want a 90 or higher level of confidence
          # Med Field is 95 or higher-- usually 97
                  
                                  
# F- Test is good at telling us if any of variables (doesn't tell us which one)
# are significant usually denoted with F-test statistic < critical value 
# Note: Test-Statistic is also called P-Value (Probability Value)
# Note: a critical value can be looked up in an F-test Distribution table
  # It depends on Alpha and  all of your variables' dfs
   # df means Degree of Freedom
    # Note: Alpha = 1-Confidence Interval Percent
      # If CI= 95%, then Alpha = 1-.95 -> .05
       # If F-stat < alpha is True, then some variable is significant
         # If False, then some variable(s) can be exclude

# T-Test is good at telling us if a certain variable is significant or not
  # in which shows up in our Coefficient Significance Chart
    # In other words, if your p-value < critical value (which is AlPHA)
      # then your variable is meaningful
        # P-value is denoted as "Pr(>|t|)"
                          
                          
# Assumption to KNOW: ALL PROBLEMS have an assumption of CI= 95%
# Therefore alpha is always 1-.95 = .05
# Assumes that you know that F test ~ (t-test)^2

                          
                          
                             #### TLDR ####
                          
# Alpha is 1- Confidence Interval
# F Test tests if ANY variable is meaningful
# T test test if a SPECIFIC variable is meaningful
# F- test ~ (T-Test)^2
# R^2 is correlation
# So if F fails, then don't check t-test

                          
                  
                          
                          
                            #### Problem e. ####
                          
                          
#Load the boot package,
#access documentation,
#and create scatter plot matrix

library(boot)
data(nuclear)
?nuclear
pairs(nuclear)





                            #### Problem f. ####


#Fit and summarize a linear regression model: cost ~ t1 + t2

fit1 <- lm(cost ~ t1 + t2, data = nuclear)
summary1 <- summary(fit1)
summary1
cat("Model 1 R-squared:", round(summary1$r.squared, 4), "\n")


# Only checks the variables- Not the INTERCEPT
cat("Coefficient significance:\n\n")
cat("t1 is", ifelse(summary1$coefficients["t1", "Pr(>|t|)"] < 0.05, "significant", "not significant"),
    "(p =", round(summary1$coefficients["t1", "Pr(>|t|)"], 4), ")\n\n")
cat("t2 is", ifelse(summary1$coefficients["t2", "Pr(>|t|)"] < 0.05, "significant", "not significant"),
    "(p =", round(summary1$coefficients["t2", "Pr(>|t|)"], 4), ")\n\n")

                            #### Problem g. ####

#Refit the model including 'date'

fit2 <- lm(cost ~ t1 + t2 + date, data = nuclear)
summary2 <- summary(fit2)
summary2
cat("Model 2 R-squared:", round(summary2$r.squared, 4), "\n")
cat("Coefficient significance:\n")
cat("t1 is", ifelse(summary2$coefficients["t1", "Pr(>|t|)"] < 0.05, "significant", "not significant"),
    "(p =", round(summary2$coefficients["t1", "Pr(>|t|)"], 4), ")\n\n")
cat("t2 is", ifelse(summary2$coefficients["t2", "Pr(>|t|)"] < 0.05, "significant", "not significant"),
    "(p =", round(summary2$coefficients["t2", "Pr(>|t|)"], 4), ")\n\n")
cat("date is", ifelse(summary2$coefficients["date", "Pr(>|t|)"] < 0.05, "significant", "not significant"),
    "(p =", round(summary2$coefficients["date", "Pr(>|t|)"], 4), ")\n\n")

cat("Model 1 vs Model 2 \n")
cat("Model 2 R-squared is", 
    ifelse(summary2$r.squared > summary1$r.squared, "higher (better fit)", "lower (worse fit)"), "\n")

                          #### Problem h. ####

#Fit a third model with date, cap, and ne

fit3 <- lm(cost ~ date + cap + ne, data = nuclear)
summary3 <- summary(fit3)
summary3



# Seems like Model 3 is the best model
# Nonetheless, a better way to get a better model 
# would be use lm with all variables and use F-test to see
# if the model has any significance
# Then include and exclude any variables that aren't significant

cat("Model 3 R-squared:", round(summary3$r.squared, 4), "\n")
cat("Fitted model equation:\n")

intercept <- round(coef(fit3)["(Intercept)"], 2)
date_coef <- round(coef(fit3)["date"], 2)
cap_coef <- round(coef(fit3)["cap"], 2)
ne_coef <- round(coef(fit3)["ne"], 2)

cat("cost =", intercept, "+", date_coef, "* date +", cap_coef, "* cap +", ne_coef, "* ne\n")

cat("Coefficient significance:\n")
cat("date is", ifelse(summary3$coefficients["date", "Pr(>|t|)"] < 0.05, "significant", "not significant"),
    "(p =", round(summary3$coefficients["date", "Pr(>|t|)"], 4), ")\n\n")
cat("cap is", ifelse(summary3$coefficients["cap", "Pr(>|t|)"] < 0.05, "significant", "not significant"),
    "(p =", round(summary3$coefficients["cap", "Pr(>|t|)"], 4), ")\n\n")
cat("ne is", ifelse(summary3$coefficients["ne", "Pr(>|t|)"] < 0.05, "significant", "not significant"),
    "(p =", round(summary3$coefficients["ne", "Pr(>|t|)"], 4), ")\n\n")



# 95% Confidence Intervals

cat("\n95% Confidence Intervals for Model 3 coefficients:\n")
print(confint(fit3))


