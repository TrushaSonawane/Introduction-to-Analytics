
library(pacman)
library(tidyverse)

# binomial sample aka flipping a coin for getting heads and tails

bino_sample <- function(){
  s1 <- rbinom(1000, 40,0.25)
  df<- tibble(s1)
  library(ggplot2)
  ggplot()+geom_histogram(aes(s1))
}
bino_sample()


geom_sample <- function(){
  s1 <- rgeom(10000,0.125)
  df<- tibble(s1)
  library(ggplot2)
  ggplot()+geom_histogram(aes(s1))
  }
geom_sample()


# multinomial sample aka throwing a 6 face dice

multin_sample <- function(){
  s1 <- rmultinom(1000, 10,1/6)
  df<- tibble(s1)
  library(ggplot2)
  ggplot()+geom_histogram(aes(s1))
}
multin_sample()

#or

rmultinom(8,5,c(1/6,1/6,1/6,1/6,1/6,1/6))

# poisson sampling

poiss_sample <- function(){
  s1 <- rpois(10000, 50)
  df<- tibble(s1)
  library(ggplot2)
  ggplot()+geom_histogram(aes(s1))
}
poiss_sample()



mu = 145
sigma = 20
sample_of_means = seq(1, 1000)

for (times in seq(1, 1000)) {
  
  height_samp<-rnorm(10,mu,sigma)
  #ggplot() + ggplot_histogram(aes(height_samp))
  sample_mean<-mean(height_samp)
  sample_of_means[times]= mean(height_samp)

}

print(sample_mean)



height_samp<-rnorm(100, mu, sigma)
ggplot() + geom_histogram(aes(height_samp))
mean(height_samp)




mu = 145
sigma = 20
lamda = 1
sample_of_means = seq(1, 1000)

for (times in seq(1, 1000)) {
  
  height_samp<-rpois(20,lamda)
  #ggplot() + geom_histogram(aes(height_samp))
  sample_mean <- mean(height_samp)
  sample_of_means[times] = mean(height_samp)
  
}
ggplot() + geom_histogram(aes(sample_of_means))


x <- rbinom(200,4,0.5)
y <- rnorm(200,50,5)

ggplot()+ geom_point(aes(x,y))

library(ggbeeswarm)
ggplot()+geom_beeswarm(aes(x,y))
ggplot()+geom_beeswarm(aes(x,y), cex=2.75)

#likelihood analysis
dunif(2.5,0,4)
dnorm(2.5,0,1)

dunif(2.5, 0, 4)
dunif(2.5, 0, 6)

dnorm(2.5,2.5,2)
dnorm(2.5,200,75)

dunif(0.1, 0, 4)*dunif(0.89, 0, 4)
dunif(0.1, 0, 6)*dunif(0.89, 0, 6)


dunif(0.89, 0, 4)
dunif(0.89, 0, 6)

dunif(0.1, 0, 4)/dunif(0.1, 0, 6)

(dunif(0.1, 0, 4)*dunif(0.89, 0, 4))/(dunif(0.1, 0, 6)*dunif(0.89, 0, 6))


seq1 <- c(1,5,2,7,3,6,4,2)
mean(seq1)
dnorm(seq1,1,1)
dnorm(seq1,4,2)

prod(dnorm(seq1,1,1))
prod(dnorm(seq1,4,2))

prod(dnorm(seq1,4,2))/prod(dnorm(seq1,1,1))
.


seq2 <- rnorm(100,100,16)
sum(log(dnorm(seq2,100,16)))

log(sum(dnorm(seq2,100,16)))/log(sum(dnorm(seq2,97,1)))


exp(log(sum(dnorm(seq2,100,16))))/exp(log(sum(dnorm(seq2,97,1))))

