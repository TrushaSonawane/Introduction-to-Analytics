#AUTHOR: TRUSHA SONAWANE
#CREATED: 2024-09-16
#CLASS: ALY6000

cat("\014") # clears console
rm(list = ls()) # clears global environment
try(dev.off(dev.list()["RStudioGD"]), silent = TRUE) # clears plots
try(p_unload(p_loaded(), character.only = TRUE), silent = TRUE) #clears packages
options(scipen = 100)#disables scientific notation for entire R session



123*453 #multiplication
5^2*40 # Exponentiation and multiplication
TRUE & FALSE #logical AND
TRUE| FALSE #logical OR
75 && 10 #logical with short-circuiting
75 / 10 #division

first_vector <- c(17,12,-33,5) #created vector with mixed integers

counting_by_fives <- c(5,10,15,20,25,30,35) #vector counting by 5

second_vector <- seq(10,31,2) #created sequence

counting_by_fives_with_seq <- seq(from = 5, to = 35, by = 5) #sequence from 5 to 35 by the count of 5

third_vector <- rep(first_vector, 10)
rep_vector <- rep(0, 20)

fourth_vector <- 10:1 #sequence from 10 to 1

counting_vector <- 5:15 #sequence from 5 to 15

grades <- c(96,100,85,92,81,72) #created vector of grades

bonus_points_added <- grades+3 #added 3 to the vector

one_to_one_hundred <- 1:100 #sequence from 1 to 100

reverse_numbers <- seq(100,-100, by=-3) #reversed the sequence from 100 to -100 by 3


#20 is added to the list second_vector
second_vector+20

#we multiplied list second_vector by 20
second_vector*20

#getting True value with the condition of all value greater than 20 print true
second_vector>=20

#print all True values in second_vector that are not equal to 20
second_vector != 20


total <- sum(one_to_one_hundred)

average_value <- mean(one_to_one_hundred)

median_value <- median(one_to_one_hundred)

max_value <- max(one_to_one_hundred)

min_value <- min(one_to_one_hundred)

first_value <- second_vector[1]

first_three_values <- second_vector[1:3]

vector_from_brackets <- c(second_vector[1], second_vector[5], second_vector[10], second_vector[11])


vector_from_boolean_brackets <- first_vector[c(FALSE,TRUE,FALSE,TRUE)]
#the logical list is compared to the first_vector list and then only true values are saved as the result

second_vector >= 20 #all the values in the list second_vector that are equal to or more than 20 are printed as TRUE value

ages_vector <- seq(from = 10, to = 30, by = 2) #this line of code makes a sequence that starts from 10 and ends at 30 and stores all the values from 10 to 30 by the increment of 2

ages_vector [ages_vector >= 20] #all the values stored in the list second_vector that are greater than or equal to 20 are printed

lowest_grades_removed <- grades [grades >= 85]

middle_grades_removed <- grades[-c(3,4)]

fifth_vector <- second_vector[-c(5,10)]

set.seed(5)
random_vector <- runif(n = 10, min = 0, max = 1000)
sum_vector <- sum(random_vector)
cumsum_vector <- cumsum(random_vector)
mean_vector <- mean(random_vector)
sd_vector <- sd(random_vector)
round_vector <- round(random_vector)
sort_vector <- sort(random_vector)

#37
#The following line of code sets the seed for random number generation
set.seed(5)
#The following line of code generates 1000 random numbers from a normal distribution, and as mentioned in the parameter the mean is 50 and standard deviation is 15
random_vector <- rnorm(n=1000, mean = 50, sd = 15)
random_vector

#38
hist(random_vector) #the function hist show the histogram for the random_vector data set

library(pacman)
p_load(tidyverse)

first_dataframe <- read.csv("ds_salaries.csv")

head(first_dataframe) 
#this will display the first 6 rows of the data frame

head(first_dataframe, n = 7) 
#the code displays the first 7 rows of this data frame

names(first_dataframe) 
#this code gets the names of the columns in the data frame

smaller_dataframe <- select(first_dataframe, job_title, salary_in_usd)
smaller_dataframe
#selects the columns 'job_title' and 'salary_in_usd' from the data frame and store in a new data frame

better_smaller_dataframe <- arrange(smaller_dataframe,desc(salary_in_usd)) 
#this line of code arranges the rows of the smaller data frame in descending order of 'salary_in_usd'

better_smaller_dataframe <- filter(smaller_dataframe, salary_in_usd > 80000)
better_smaller_dataframe
#the line of code filters the rows of the smaller data frame to include only those with 'salary_in_usd' greater than 80000

better_smaller_dataframe <- mutate(smaller_dataframe, salary_in_euros = salary_in_usd * 0.94)
better_smaller_dataframe
#this line of code adds a new column 'salary_in_euros' to the smaller data frame, converting 'salary_in_usd' to euros

better_smaller_dataframe <- slice(smaller_dataframe,1,1,2,3,4,10,1)
better_smaller_dataframe 
# selects the specific mentioned rows from data frame

ggplot(better_smaller_dataframe)+geom_col(mapping = aes(x= job_title, y=salary_in_usd), fill ="blue")+
  xlab("Job Title")+ylab("Salaries in US Dollars")+labs(title = "Comparison of Jobs ")+
  scale_y_continuous(labels = scales::dollar)+
  theme(axis.text.x = element_text(angle = 50, hjust = 1))
#the code above creates a bar graph with blue colored bars with labels and titles.
