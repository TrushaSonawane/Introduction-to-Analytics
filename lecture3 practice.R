#lecture3
#Trusha Sonawane
#Date: 2024-09-30

cat("\014") # clears console
rm(list = ls()) # clears global environment
try(dev.off(dev.list()["RStudioGD"]), silent = TRUE) # clears plots
try(p_unload(p_loaded(), character.only = TRUE), silent = TRUE) #clears packages
options(scipen = 100) # disables scientific notion for entire R session

library(pacman)
p_load(tidyverse)


#gets a number as input and adds integers
#from 1 to the input number, and return the result
#parameters:
#n, integer, the biggest number in the sequence, can be any positive number
#return:
#an integer containing the sum of all integers that is less than equal to n

sum_to_n <- function(n){
  count <- 1
  total <- 0
  while(count <= n){
    total <- total+count
    print(total)
    count<-count+1
    
  }
  return(total)
}
sum_to_n(15)

#gets a number as input and adds integers
#from 1 to the input number, and return the result
#parameters:
#n, integer, the biggest number in the sequence, can be any positive number
#return:
#an integer containing the sum of all integers that is less than equal to n

sum_to_n_for <- function(n){
  total <- 0
  for (count in 1:n) {
    print(count)
    total <- total+count
    
  }
  return(total)
}
sum_to_n_for(5)


#adds the corresponding items in two list
#parameters:
#list1- a list of numbers
#list2- a second list of numbers
#returns:
#a list containing the sum of each corresponding item
add_lists <- function(list1, list2){
  if(length(list1) != length(list2)){
    return(NA)
  }
  list3 = rep(0, length(list1))
  for (index in 1:length(list1)) {
    list3[index] <- list1[index]+list2[index]
  }
  return(list3)
}

print_list <- function(list1){
  for (item in list1) {
    print(item)
    
  }
}
a<-5



library(ggplot2)
library(tidyverse)


normal_data <- rnorm(10000,10,20)
mean(normal_data)
norm_df <-tibble(sample = normal_data)
ggplot(norm_df, aes(sample))+geom_histogram()

library(ggExtra)
height <- rnorm(1000, 160, 20)
weight <- rnorm(1000, 40+0.5*height, 20)
hw_df <- tibble(height=height, weight=weight)
p<-ggplot(hw_df, aes(x = height, y=weight)) + geom_point() 

ggMarginal(p,type="histogram")
ggMarginal(p, type = "density")
ggMarginal(p, type = "boxplot")
ggMarginal(p, type = "violin")

library <- read_csv("library.csv")
l2_df <- mutate(library, half_reg = Registrations /2)

save <- c("Registrations", "Year")
l2_df[c]
