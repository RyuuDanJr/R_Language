      # Exercise 3.1 and 3.2#    and    # IMPORTING TABLE AS CSV EXERCISE #

# Question A of 3.1

A <- c(4.3,3.1,8.2,8.2,3.2,0.9,1.6,6.5)
Matrix_A <- matrix(data=A,nrow=4,ncol=2, byrow=TRUE)

print(Matrix_A)


# Question B of 3.1

Matrix_B <- Matrix_A   #assigns Matrix A to Matrix B
new_Matrix_A <- Matrix_B[-2,]  #can be any row, I choose row 2
print(dim(new_Matrix_A))


# Question C of 3.1

MatA <- Matrix_A
#sorts column two from smallest to largest

MatA[,2] <- sort(x=MatA[,2], decreasing= FALSE) 

print(MatA)

# Question D of 3.1

MatB <- matrix(data=MatA[-4,-1])

print(MatB)  #We should get a 3x1 matrix


# Question E of 3.1

MatE <- MatA[3:4,] #gets every element in row 3 and 4 
print(MatE)   #result is a new 2x2 Matrix 

                  #Could've Done

#MatE <- matrix(data=MatA[3:4,],nrow=2, ncol=2, byrow= False)


# Question F of 3.1 

neg_half_Diag_MatE = diag(x=MatE)* -1/2  #gets the numbers on the diag of MatE * -1/2
print(neg_half_Diag_MatE)
MatF <- MatA

MatF[4, 2] <- neg_half_Diag_MatE[1]  # -1.6
MatF[1, 2] <- neg_half_Diag_MatE[2]  # -4.1
MatF[4, 1] <- neg_half_Diag_MatE[1]  # -1.6
MatF[1, 1] <- neg_half_Diag_MatE[2]  # -4.1
print(MatF)



      #New Assessment of 3.2#


# Question A of 3.2

vec <- c(1,2,2,4,7,6)
vec2 <-10*c(1:6)

first_matrix <- matrix(data=vec,nrow=3, ncol=2, byrow=T)
second_matrix <- matrix(data=vec2, nrow=3, ncol=2, byrow=T)
diff_matrix <- first_matrix - second_matrix
diff_matrix
result_matrix <- 2/7*diff_matrix
result_matrix


# Question B of 3.2


                #IMPORTANT IDEA: IF NCOL OF MATRIX A DOESN'T EQUAL#
                #NROW OF MATRIX B, THEN WE CAN'T PERFORM MATRIX MULTIPLICATION
  
  #Part i
  
m_A <- cbind(c(1,2,7))
m_B <- cbind(c(3,4,8))

print(ncol(m_A))

print(nrow(m_B))



# Since ncol of m_A doesn't equal nrow of m_B
# Matrix Multiplications fails, Should Throw as ERROR

print("Can't Multiple")

  


  #Part ii
transpose_m_A <- t(m_A) #finds transpose 

print(ncol(transpose_m_A) ) #gives the ncol of transpose of m_A


 # since ncol of transpose = nrow of m_B, we can multiple
  # 1x3 times by a 3x1 = 1x1 matrix
    #so, we should get one number as an output

print(transpose_m_A%*%m_B)


  #Part iii
transpose_m_B <- t(m_B)
first_result <- m_A%*%transpose_m_A
print(ncol(transpose_m_B))      #finds the ncol of transpose of m_B


print(nrow(first_result))     #finds the nrow of m_A* t(m_B)

print(dim(transpose_m_B))

print(dim(first_result))

    # since ncol = nrow  we can multiple
      # 1x3 times by a 3x3  = 1x3 matrix
        #so, we should get one row of three numbers as an output


print(transpose_m_B%*%first_result)



    #Part iv
      #Same thing as Part iii just flip Matrices

print(nrow(transpose_m_B))  #finds the nrow of transpose of m_B
print(ncol(first_result)) #finds the ncol of m_A* t(m_B)


# since ncol doesn't equal nrow  we can't multiple
print("Can't Multiple")

    



      #Part v

second_result <- m_B%*%transpose_m_B

print(dim(second_result)) 
print(dim(first_result))
print(dim(100*diag(x=3)))
    
  #Since all matrices have a 3x3 Dim
  # Then the Addition and Subtraction will be a 3x3 matrix



# adds second result and first result, then
  # subtracts 100 times the identity matrix of 3
result <- second_result+ first_result-100*diag(x=3)


#we can attempt an inverse since it's a square matrix

inv_result <- solve(result) #gets the inverse

print(inv_result)


# Question C of 3.2


matrix_C <- cbind(c(2,0,0,0),c(0,3,0,0),c(0,0,5,0),c(0,0,0,-1))

inverse_m_C <- solve(matrix_C)
sol <- (inverse_m_C%*%matrix_C)-diag(x=4)


# since, we know that Inverse(A)*A = I
# Inverse(C)*C = I_4 (rank is 4 because of the dim(C)=4)
# we should get I_4 - I_4 = Zero Matrix in R4
sol


           



                             # New Assessment IMPORTING CSV  #

data_csv <- read.csv("C:/Coding_Stuff/Table_for_HW2.csv")  #OR IMPORT DATASET USING R'S ENVIRONMENT


summary(data_csv)  #prints a summary of the data set


# Question 1

subject_avgs <- colMeans(x=data_csv[,2:4])
subject_avgs

highest_avg <- names(which.max(subject_avgs))
lowest_avg <- names(which.min(subject_avgs))



cat("The Highest Avg is in ", highest_avg, " with: ", 84.2 , '\n')
cat("The Lowest Avg: ", lowest_avg, " with: ", 79.0, '\n')

# Question 2

student_avgs <- rowMeans(x=data_csv[,2:4]) #calculates the means of the student's grade
student_avgs

top_student <- (which.max(student_avgs)) #returns an index that matches a student in data_csv
stud_finder <- data_csv[top_student,1]    #finds the student in data_csv with the highest average 

cat("Student: ", stud_finder, "has the highest average amongst students", "\n" )


# Question 3

std_dev <- apply(data_csv[,2:4],2,sd)   #finds the standard deviation of each subject
std_dev

std_median <- apply(data_csv[,2:4],2, median)  #Just tells us the midpoint grade of each subject
                                              #(def of the median)
std_median

    # These deviations tells us that most scores here are normal and very common
      #But this also tells us there's HIGH VARIABILITY in each subject in this data set 
        # MEANING: grades will fluctuate up and down often


      #68% of grades will fall in mean-std, mean, mean+std
        # which is 70.5, 82, 93.59 for Math
        # which is 66.92, 79, 91.08 for Science
        # which is 73.7, 84.2, 94.7 for English

# Question 4
stud_std_dev <- apply(data_csv[,2:4],1,sd)   #finds the standard deviation of each subject
stud_std_dev

most_cons_stud <- which.min(stud_std_dev) #finds the minimum in stud_std_dev list

cat("Student: :", data_csv[most_cons_stud,1], "is the most consistent student", "\n")


# Question 5

data_csv

                          #From the data#

print("Student D does significantly better than everyone in every subject")
print("Student E does significantly worse than everyone in every subject")



# Question 6

print("Student E has the lowest score in every subject")


cat("This could mean Student E has bad test taking skills; ", "\n",
    "The classes are too hard for Student E; ", "\n",
    "Student E might need extra instruction", "\n")

# Question 7
range_subj <- sapply(X=data_csv[,2:4], (function(X)max(X,na.rm= T)-min(X,na.rm=T)))
range_subj

cat("The subject with the highest variability in grades is Science with a score of: ",
    max(range_subj), "\n")
cat("This means sense, since Science has the highest standard deviation with a score of: 
    ", max(std_dev), "\n")


# Question 8
total_pts <- rowSums(data_csv[,2:4])        #adds up rows in data_csv
mod_df <- data_csv
mod_df$Total <- total_pts   #adds a column to mod_df named Total and
                            #puts total pts values in there
mod_df$Rank <- rank(-mod_df$Total) #adds a column to mod_df named 
                              #Rank and puts student in a Ranking based off Total
mod_df$Avg <- student_avgs
mod_df$Rank_off_Avg <- rank(-mod_df$Avg)

mod_df

cat("If ranking changed based on avg rather than total pts,
 then we should get 'FALSE' if we check both list with identical. ","\n", 
    "If 'TRUE', then ranking is the same.", "And, value = "
    , identical(mod_df$Rank_off_Avg, mod_df$Rank), "\n")


print("Rank didn't change")
#  Question 9

normalize_formula <- function(X){
  ((X-min(X,na.rm=T))/(max(X,na.rm=T)-min(X,na.rm=T))) 
  #Normalized data off of min and max
}
z_score_norm <- function(X){
  (X-mean(X))/sd(X)
}
normalized_df <- data_csv
normalized_df$N_Data<- sapply(X=data_csv[,2:4],FUN= normalize_formula)
normalized_df$Z_Score <-sapply(X=data_csv[,2:4],FUN= z_score_norm)
(normalized_df)

#finds total pts based off of z_score and min-max normalizations
N_data <-round(sapply(X=data_csv[,2:4],FUN= normalize_formula),3)
Z_score <- round(sapply(X=data_csv[,2:4],FUN= z_score_norm),3)


#creates a matrix that holds all normalized data and student rankings

normalized_matrix <- cbind(N_data, Z_score)
normalized_matrix
N_data_total <- round(rowSums(normalized_matrix[,1:3]),3)
Z_score_total <- round(rowSums(normalized_matrix[,4:6]),3)

N_data_total
N_rank <- rank(-N_data_total)
Z_score_total
Z_rank <- rank(-Z_score_total)

complete_matrix <- cbind(toupper(letters[1:5]),N_data,N_data_total,
                         N_rank, Z_score, Z_score_total,Z_rank)
complete_matrix

                        # What does this data tells us #

cat("Student D performed the best in every subject represented by '1'", "\n",
"in everyMinMax Normalized Columns")

cat("Student E performed the worst in every subject represented by '0'", "\n",
"in every MinMax Normalized Columns")

cat("N_data_Total only tells us if a student overall is doing better than another", "\n",
    0, ": means they're the min in that dataset column",
    1, ": means they're the max in that dataset column", "\n")

cat("Z_score meanings: if z_score < 0, then the grade is worse than average; 
    if z_score= 0, then grade equals the average",
    "\n","if z_score > 0, then the grade is better than the average")

cat("Z_score_total tells us how good a student performed based on the mean of each subject", "\n",
    "If Z_score_total >= 0, then that student scored average in every subject or HIGHER", "\n",
    "If Z_score_total < 0, then that student did worst than the average in every subject")


  # Question 10
    # IF given grades, then we must look at the average in every course
    # Then I would assign grades based on the mean of the subject and the std_dev


cat( "A 'B' in Math is: ", subject_avgs[1], "\n",
    "A 'B' in Science is: ", subject_avgs[2], "\n",
    "A 'B' in English is: ", subject_avgs[3], "\n")

# Subject averages and standard deviations
math_avg <- subject_avgs[1]
sci_avg  <- subject_avgs[2]
eng_avg  <- subject_avgs[3]

math_dev <- std_dev[1]
sci_dev  <- std_dev[2]
eng_dev  <- std_dev[3]

# Normalized grades
grades_math    <- normalized_df[, 2]
grades_science <- normalized_df[, 3]
grades_english <- normalized_df[, 4]

# Define 11 grade labels
labels <- c("F", "D-", "D", "C-", "C", "C+", "B", "B+", "A-", "A", "A+")

# Function to generate 11 equal-width intervals centered around mean
create_breaks <- function(avg, dev) {
  lower <- avg - 2* dev
  upper <- avg + 2* dev
  seq(lower, upper, length.out = 12)  # 11 intervals need 12 breakpoints
}

# Create breakpoints for each subject
breaks_math <- create_breaks(math_avg, math_dev)
breaks_sci  <- create_breaks(sci_avg, sci_dev)
breaks_eng  <- create_breaks(eng_avg, eng_dev)

# Apply cut with right = FALSE
letter_grades_math <- cut(grades_math, breaks = breaks_math, 
                          labels = labels, right = FALSE)
letter_grades_sci  <- cut(grades_science, breaks = breaks_sci,
                          labels = labels, right = FALSE)
letter_grades_eng  <- cut(grades_english, breaks = breaks_eng, 
                          labels = labels, right = FALSE)

# Compile into a data frame
grades_df <- data.frame(
  Student = toupper(letters[1:5]),
  Math    = letter_grades_math,
  Science = letter_grades_sci,
  English = letter_grades_eng
)

# Output
grades_df

