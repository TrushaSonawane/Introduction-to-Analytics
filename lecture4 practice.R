#z-score takes a data point and finds out how extreme of a values the data point is, relative to the distribution
#from which it comes, defined by mu, its mean , and sd, its standard deviation
#returns the z-score which s a real number

z_score <- function(x,mu,sd){
  return((x-mu)/sd)

}

zs_test <- function(){
  sd <- 1
  mu <- 0
  x <- 5
  expected <- x
  actual <- z_score(x,mu,sd)
  compare_values(expected, actual)
  
  
  if(expected!=actual){
    print("test failed")
  }else{
    print('Passed')
  }
  
  for(test in seq(1,100)){
    x = runif(1, -100, 100);
    sd = runif(1, -100, 100);
    expected <- x/sd
    actual <- z_score(x,mu,sd)
    }

compare_values <- function(expected, actual){
  if(expected!=actual){
    print("test failed")
  }else{
    print('Passed')
  }
}

}

