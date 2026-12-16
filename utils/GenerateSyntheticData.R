library(readr)
library(dplyr)
library(ggplot2)

generate_linear_model <- function(N=10,lower=2,upper=100,b0=100, b1=-0.2, sd=2,seed=100,use_seed=TRUE){
  if (use_seed)
    set.seed(seed)
  data_x <- runif(N,lower,upper)
  data_y <- b0 + b1 * data_x + rnorm(N,sd=sd)
  tibble(Y=round(data_y,1),X=round(data_x,1))
}

test <- generate_linear_model()

ggplot(test,aes(x=X,y=Y))+geom_point()+geom_smooth(method="lm")

#write_csv(test,"datasets/synthetic/LM_01.csv")