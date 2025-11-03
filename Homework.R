
#This is all the exercises for R class. Note: exercises are from 2.1 to 2.5#


        #Problem A. of 2.1 

a <- 2.3 		#Let a= 2.3
Top <- (6*a + 42) 		# This is the top part of the equation
Bottom <- (3^(4.2-3.62))		#This is the bottom part of the equation
Result <- (Top/ Bottom)
print(Result) # Note, we wanted to check if this equation = 29.50556

#Problem B. of 2.1
#Check which expression equals -4 squared plus 2, which is 18

i <- (-4)^2 +2 
ii <- -4^2+2
iii <- (-4)^(2+2)
iiii <- -4^(2+2)

print(i) 			#should be the right answer 
print(ii) 			#incorrect
print(iii) 			#incorrect
print(iiii)			#incorrect

# i is correct

#Problem C. of 2.1

	#we want to find the sort of half of the average of numbers

numbers_vec <- c(25.2,15, 16.44 , 15.3 , 18.6) #making them into a vector, so I can use mean
mean_numbers <- mean(x=numbers_vec)
half_mean <- mean_numbers/2 			#we want to half the mean
sqrt_half_mean <- sqrt(half_mean) 			#takes the sort of mean
print(sqrt_half_mean) 


#Problem D. of 2.1 



result <- log(x=0.3, base=exp(x=1))    #could also do result <- log(x=.3) because the default base is e, which is ln(.3)
print(result)  



#Problem E. of 2.1

transform <- exp(x=result)

print(transform)         #we should get .3 back because e and ln(x) reduce out to 1. e^(ln(x))= x , so e^(ln(.3))= .3



#Problem F. of 2.1

show <- -.0000000042356322
print( show ) 			#should reduce this to sci-notation. Answer should be -4.2356322 *10^(-9)








		                            	#New Assessment of 2.2#


#Problem A. of 2.2 

mynumber <- 3^(2)* 4^(1/8)  #we wanted to create an object that stores 3^2 * 4^(1/8)

#Problem B. of 2.2

my_new_number <- mynumber/2.33 
print(my_new_number)	#we wanted to overwrite Problem A and divide it by 2.33 and print that result to the screen

#Problem C. of 2.2 

new_object <- (-8.2 * 10^(-13))  #we wanted to created a new object with that value 

#Problem D. of 2.2 

print(my_new_number * new_object)	#we wanted to print 'directly' to the screen the result of ( Problem B * Problem C)












		                                        	#New Assessment of 2.3#


#Problem A. of 2.3 

my_seq <- seq(from=5, to=-11, by=-0.3)
print(my_seq)   #Displays the sequence from 5 to -11. Note: since 5 and -11 aren't divisible by 3, the seq won't include the to value in this case



#Problem B. of 2.3 

# We want to reverse the sequence, so flip the from value to -11 and to value to 5

rev_my_seq <- seq(from=-11, to=5, by=0.3)
print(rev_my_seq)


#Problem C. of 2.3

myvec <- c(-1,3,-5,7,-9)
rep_myvec <- rep(x=myvec, times=2, each=10) 	# repeats myvec twice but each element repeats 10 times
sorted_rep_myvec= sort(x=rep_myvec,decreasing=TRUE) # this sorts the repetiton vector 
print(sorted_rep_myvec)

#Problem D. 2.3 

myvec1 <- c(6:12)   
myvec2 <- c(rep(x=5.3, times=3)) 
myvec3 <- c(seq(from=102, to=length(sorted_rep_myvec),length.out=9))
myvec4 <- c(-3)

my_complete_vec <- c(myvec1,myvec2,myvec3, myvec4)
print(my_complete_vec)

#Problem E. 2.3

print(length(my_complete_vec)) #Proving the length of the reconstructed vector 










			                            #New assessment of Execrise 2.4#

myvec1 <- c(seq(from=3,to=6,length.out= 5))
partvec2 <- c(2,-5.1,-33)   				#Makes an object to hold the vector 2, -5.1, and -33
myvec2 <- c(rep(x=partvec2, times=2))
myvec3 <- c(7/42 + 2)
ordered_vec <- c(myvec1, myvec2, myvec3)

print(ordered_vec)

#Problem B. of 2.4

new_vec1 <- ordered_vec[-(2:11)]
print(new_vec1)

#Problem C. of 2.4

len_ordered_vec <- length(x=ordered_vec)
new_vec2 <- ordered_vec[-c(1,len_ordered_vec)]
print(new_vec2)

#Problem D of 2.4
	
recon_ordered_vec <- c(new_vec1[1],new_vec2, new_vec1[length(x=new_vec1)]) 	#  takes the first element of new_vec1, new_vec2, and the last element of new_vec1 and stores them in a vector 
print(recon_ordered_vec)

#Problem E. of 2.4

new_ordered_vec <- sort(x=ordered_vec, decreasing = FALSE)
print(new_ordered_vec)

#Problem F. of 2.4

colon_method_vec <- new_ordered_vec[length(new_ordered_vec):1]
check_answer <- (sort(x=new_ordered_vec, decreasing = TRUE))
identical(colon_method_vec, check_answer)  #checks to see if the vectors are exactly the same

#Problem G of 2.4


mod_new_vec2 <- c(rep(x=new_vec2[3],times=3), rep(x=new_vec2[6], times= 4),rep(x=new_vec2[length(x=new_vec2)],times=1))
print(mod_new_vec2)


#Problem H of 2.4

problem_E <- new_ordered_vec
problem_E[c(1, 5:7, length(problem_E))] <- 99:95
print(problem_E)









	                              	#New Assessment 2.5#

#Problem A. of 2.5

vec <- c(2,0.5,1,2,0.5,1,2,0.5,1)
repetition <- c(2, 0.5, 1)
transformed_vec <- vec/ repetition
print(transformed_vec)

#Problem B. of 2.5

vec_Fah <- c(45,77,20,19,101,120,212)  
Cel_conv <- 5/9*(vec_Fah-32)
print(Cel_conv)

#Problem C. of 2.5


a <- c(2,4,6)
b <- c(1,2)
# I need a 6 Dimensional vector, so let's repeat b three times
b_rep <- c(rep(x=b, each=3)) 
# if i multiply by a (scales) for b_rep, then i should get the result needed.
solution <- a*b_rep
print (solution)

#Problem D. of 2.5

solution[2:5] <- c(-.1, -100)
print(solution)











		# Simulating a Die Sim 1 #

die <- 1:6  # makes a six sided die 

dice <- sample(die, size=2, replace= TRUE) #rolls two dies with replacement true.
print(dice)
print(sum(dice))   #values won't change values are static


		# Simulating a Die Sim 2#

roll <- function(){
	die <- 1:6   

	dice <- sample(die, size=2, replace= TRUE) 
	print(dice)
	print(sum(dice))
	
}
roll() #prints the result of rolling the two independent dies


		#Simulating a Die Sim 3#
rollb <- function(bones = 1:6){

	dice <- sample(bones, size=2, replace= TRUE)
	print(dice)
	print(sum(dice))
}
rollb()










































































