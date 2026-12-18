library(dplyr)
library(ggplot2)

iris1 <- iris %>%
           select(Species,Petal.Length,Petal.Width)

ggplot(iris1,aes(x=Petal.Length,y=Petal.Width,colour=Species))+
  geom_point()

iris1 <- iris1 %>%
          mutate(Iris_Class=ifelse(Species=="setosa",0,ifelse(Species=="versicolor",1,2))) %>%
          select(Iris_Class,Species,Petal.Length,Petal.Width)

write_csv(iris1,"datasets/synthetic/IRIS_All_Data.csv")

# separate into two classes to have a very clear partition

iris2 <- iris1 %>%
          filter(Species != "virginica")

ggplot(iris2,aes(x=Petal.Length,y=Petal.Width,colour=Species))+
  geom_point()

# Add class as integer

iris2 <- iris2 %>%
          mutate(Iris_Class=ifelse(Species=="setosa",0,1)) %>%
          select(Iris_Class,Species,Petal.Length,Petal.Width)

#write_csv(iris2,"datasets/synthetic/IRIS_2_Classes.csv")

iris3 <- iris1 %>%
          filter(Species != "setosa")

ggplot(iris3,aes(x=Petal.Length,y=Petal.Width,colour=Species))+
  geom_point()

iris3 <- iris3 %>%
          mutate(Iris_Class=as.integer(ifelse(Species=="versicolor",0,1))) %>%
          select(Iris_Class,Species,Petal.Length,Petal.Width)

#write_csv(iris3,"datasets/synthetic/IRIS_2_Classes_Overlap.csv")
