                    #####     EXERCISE 1  #####



                         # Problem A #


#  find all combinations of heads and tails if a coin is tossed 3 times
  # expand grid function finds all combinations of each vector
    # Then makes a data frame with each combination


combinations <- expand.grid(
  toss1 = c("H", "T"),
  toss2 = c("H", "T"),
  toss3 = c("H", "T")
)

combinations
  
  # Note the sample space/size of flipping a coin is 
    # or IN GENERAL anything being flipped is
      # Choices ^ Flips, but our example,  Choices = 2, Flips= 3
      # So, 2^3 = 8, Therefore, 8 is the sample size

sample_size <- function(choices,flips) {
                choices ^ flips
              
}
sample_size(2,3)   # Sample Size/ Number of Combinations that can be made



                         # Problem B #


#  finds the probability of rolling at least two heads using combinations

head_counts <- apply(combinations, 1, function(x) sum(x == "H"))
at_least_two_heads <- sum(head_counts >= 2)
total_outcomes <- nrow(combinations)
probability <- at_least_two_heads / total_outcomes

probability




                       # Problem C #                       

# using the sample function to flip a coin a three times
  # and then find the probability of getting at least 2 heads
    # I wanted to simulate this experiment multiple times
      # That's why I decided to make a function to predict the P(x)
        # Note the P(x) should be close to 1/2 or .5


 experiment <- function(num_sim){
               num_heads <- 0
                for (i in 1:num_sim) {
                 flips <- sample(c("H", "T"), 3, replace = TRUE)
                   if (sum(flips == "H") >= 2) {
                    num_heads <- num_heads + 1
                   }
                 }
              
              sim_probability <- num_heads / num_sim
              sim_probability
 }
 
experiment(20000) 
  # The bigger the number of simulations 
   # The closer we get to the true value of P(x) 
    # Don't Recommend HUGE HUGE Numbers-- will be laggy




                #######       Exercise 2        ######

                


                          # Problem A #


x <- c(-4,0,1,8)   # x- values 
pdf_x <- c(.32, .48, .15, .05)  # P(x)
cdf_x <- cumsum(pdf_x)    # Running Sum of P(x)



#creates a data frame to hold all the data


prob_df <- data.frame(x=x, Pdf =pdf_x, Cdf = cdf_x)

prob_df



                    # Problem B #


par(mfrow = c(1, 2))   # Allows for two plots to be shown at the same time

# Plot 1: Bar plot of P(x)
barplot(pdf_x, names.arg = x, col = "skyblue",
        main = "P(x) vs x", xlab = "x", ylab = "P(x)")





                    # Problem C #



# Plot 2: Bar plot of CDF(x)
barplot(cdf_x, names.arg = x, col = "lightgreen",
        main = "CDF(x) vs x", xlab = "x", ylab = "CDF(x)")



                    # Problem E #


    # Note, we're dealing with money, so round to 2 decimals

EV <-  round((sum(x*pdf_x)),2) # Computes the Expected Values
cat("The expected value is: ", "$", EV, "\n")


                      
                    # Problem H #
                      

    
E_X_2 <- sum((x^2* pdf_x))  # Computes the x-values squared * P(x)
squared_EV <- EV^2    #Computes Expected Value Squared

Var_X <- round((E_X_2 - squared_EV),2)   # Finds the Variance of the Data Set
cat("The Variance is: ", "$", Var_X, "\n") 
