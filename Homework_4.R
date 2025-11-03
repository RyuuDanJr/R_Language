                     #####       Exercise 1       #####



                     #####    EXERCISE 16.1    #####


                         ###   Context    ###

      # A forested nature reserve has 13 bird-viewing platforms scattered
      # throughout a large block of land. The naturalists claim that at
      # any point in time, there is a 75 percent chance of seeing birds at
      # each platform. Suppose you walk through the reserve and visit
      # every platform. If you assume that all relevant conditions are 
      # satisfied, let X be a binomial random variable representing the total
      # number of platforms at which you see birds.          




                        ### Problem A ###

    ## Visualize the probability mass function of the binomial 
      ## distribution of interest


# Function to compute and return a data frame of probabilities using dbinom
  # All probabilities from 0 to 13

options(scipen = 999)  # Disable scientific notation


                      
                      
df_probs <- function(n, p) {
  x_values <- 0:n
  probs <- dbinom(x_values, size = n, prob = p) 
  cdf <- pbinom(x_values, size=n, prob= p)
  data.frame(x = x_values, probability = round(probs,10), CDF = round(cdf,10) )
}

# Generate data and plot
  # Note Data frames start at 1-- not 0
    # So indexes and x_values are offset by 1

df <- df_probs(n = 13, p = 0.75)

barplot(
  df$probability,
  names.arg = df$x,
  col = "skyblue",
  main = "Binomial Distribution (n = 13, p = 0.75)",
  xlab = "Number of Successes",
  ylab = "Probability"
)


                      ###   Problem B   ###

        ## What is the probability you see birds at all sites?


# Gets the last probability value from the dataframe

df$probability[14]

# Can also do

dbinom(x=13, size=13, p=.75)



                      ###   Problem C   ###

  # What is the probability you see birds at more than 9 platforms?


# We must look at x values of x>9, so 10 to 13

df$x[11:14]

values <- df$probability[11:14] #Probabilities from 10 to 13
sum(values)

# could also use dbinom #

alternate_way <- sum(dbinom(10:13, size=13, p=.75))
print(alternate_way)


                      ###    Problem D    ####

    # What is the probability of seeing birds at between 8 and 11
    # platforms (inclusive)? Confirm your answer by using only the
    # d-function and then again using only the p-function.



#Note inclusive means-- we include the endpoints 8 and 11
  # So find P(8 <= x <= 11) 
    # Can be done by:
    # Sum of P(8)+ P(9)+ P(10)+ P(11)
    # P(x <= 11) - P(x < 8 )


# Sum of over the dbinom from 8 to 11

solution1 <- sum(dbinom(x=8:11,size=13, p=.75))
print (solution1)


# Finds the P(x <= 11)

P_x_11 <- pbinom(11, size= 13, p=.75) 

# Finds the P(x < 8 )

P_x_7 <- pbinom(7, size= 13, p= .75)

solution2 <-  P_x_11- P_x_7 

print(solution2)


                     ###   Problem E   ###

# Say that, before your visit, you decide that if you see birds at
# fewer than 9 sites, you’ll make a scene and demand your entry
# fee back. What’s the probability of you embarrassing yourself in
# this way?


# This is the probability of seeing less than 9 birds

Embarrasing_Act <- 1- sum(dbinom(9:13, size= 13, p= .75))

cat("You'll embarrass yourself about: ", Embarrasing_Act ,
    " of the time", "\n")



                     ###    Problem F    ###

  # Simulate realizations of X that represent 10 different visits to the
  # reserve; store your resulting vector as an object.


# sets a seed, so results can be replicated again and again
# essentially makes things pseudo-random

set.seed(123)

# Simulates 10 results given a binomial distribution function

Results <- rbinom(n=10, size= 13, p= .75)

print(Results)


                      ###    Problem G    ###

  # Computes the mean, variance, and, standard deviation of 
  # the distribution of interest


mean_var_dev_binom <- function(n, p){
  ## q = probability of failure
  q <- (1-p)
  ## n = number of trials
  ## p = probability of success
  mean <- n*p
  variance <- (n*p*q)
  dev <- sqrt(variance)
  cat("The mean is: ", mean,"\n",
      "The standard deviation is: ", dev,"\n",
      "The variance is: ", variance, "\n"
      )
  
  
}
mean_var_dev_binom(13, .75)




                          


  #### EXERCISE 2 #####

library(tidyverse)
##install.package("psych")
library(psych)


                              #### Problem A #### 



social_df <- read.csv("C:\\Coding_Stuff\\Homework Folder\\Homework 4\\social_network.csv")
head(social_df,n=15)


# checks for "" values
social_df[(social_df$Gender == ""),]
#checks for NA values
social_df[is.na(social_df$Gender)]
#checks for null values
social_df[is.null(social_df$Gender)]



#changes empty string to NA
social_df$Gender[(social_df$Gender == "")] <- NA

  # storing the condition in a variable for clarity sake
  # also removes NA values from the Gender column
z <- !is.na(social_df$Gender)


ggplot(social_df[z,], aes(x = Gender)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Distribution of Users by Gender", 
       x = "Gender", y = "Count") +
  theme_minimal()




                            #### Problem B ####



## install.packages("e1071")
library(e1071)   # for skewness and kurtosis

age_stats <- social_df$Age[!is.na(social_df$Age)]

summary_stats <- list(
  Mean = mean(age_stats),
  Median = median(age_stats),
  Min = min(age_stats),
  Max = max(age_stats),
  SD = sd(age_stats),
  Skewness = skewness(age_stats),
  Kurtosis = kurtosis(age_stats)
)

print(summary_stats)


                        #### Problem C ####



# Drop NA in Site first
site_counts <- table(na.omit(social_df$Site))

print(site_counts)

# Or visualize results with bar plot
ggplot(social_df, aes(x = Site)) +
  geom_bar(fill = "tomato") +
  labs(title = "User Count per Social Networking Site",
       x = "Site", y = "Count") +
  theme_minimal()





