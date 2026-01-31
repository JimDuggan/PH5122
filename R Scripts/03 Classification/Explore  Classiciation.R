library(ISLR2)
library(ggplot2)
library(dplyr)

data(Default)

Default <- as_tibble(Default)

Default$num_default <- ifelse(Default$default=="Yes",1,0)

def_1 <- Default %>%
          sample_frac(0.2)
          

ggplot(def_1,aes(x=balance,y=income,colour=default))+geom_point()
ggplot(Default,aes(x=default,y=balance))+geom_boxplot()
ggplot(Default,aes(x=default,y=income))+geom_boxplot()

Default %>%
  group_by(default) %>%
  summarise(Total=n(),MeanBalance=mean(balance),MeanIncome=mean(income))

ggplot(Default,aes(x=balance,y=num_default))+geom_point()+geom_smooth(method="lm")

ggplot(Default,aes(x=balance,y=num_default))+geom_point(colour="yellow")+geom_smooth(method = "glm", family="binomial")


m1 <- lm(num_default~balance,data=Default)

predict(m1) %>% summary()

glm.fits <- glm(default~balance, data = Default, family = binomial )

beta_0 <- coef(glm.fits)[1]
beta_1 <- coef(glm.fits)[2]

