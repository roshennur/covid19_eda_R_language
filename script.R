rm(list = ls()) # removes all variables stored previously


install.packages("Hmisc", type = "source")
library(Hmisc) # import

df <- read.csv("C:COVID19_line_list_data.csv")

describe(df) #Hmisc command

#cleaned up death column
df$death_dummy <- as.integer(df$death != 0)
unique(df$death_dummy)

#death rate
sum(df$death_dummy) / nrow(df)

#AGE
#claim: people who die are older
dead = subset(df, death_dummy == 1)
alive = subset(df, death_dummy == 0)
mean(dead$age, na.rm = TRUE)
mean(alive$age, na.rm = TRUE)
# IS THIS STATISTICALLY SIGNIFICANT
t.test(alive$age, dead$age, alternative = "two.sided", conf.level = 0.99)
# if p-value < 0.05 we reject null hypothesis
# here, p-value ~ 0, so we reject the null hypothesis
# and conclude that this is statistically significant

#GENDER
#claim: gender has no effect
men = subset(df, gender == "male")
women = subset(df, gender == "female")
mean(men$death_dummy, na.rm = TRUE) #8.5%
mean(women$death_dummy, na.rm = TRUE) #3.7%
# IS THIS STATISTICALLY SIGNIFICANT
t.test(men$death_dummy, women$death_dummy, alternative = "two.sided", conf.level = 0.99)
# 99% confidence: men have from 0.8% to 8.8% higher chance of dying
# p-value = 0.002 < 0.05, so this is statistically significant


