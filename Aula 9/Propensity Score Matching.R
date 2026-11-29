##
## Propensity Score Matching
##


rm(list=ls())
dataset <- read.csv("lalonde.csv")
install.packages("MatchIt")
library(MatchIt)

head(dataset)
library(tidyverse)

#looking at the income average in 78

dataset %>%
    group_by(treat)%>%
    summarise(mean_income_78=mean(re78))
colnames(dataset)
confounders <- c("age","educ","black","hispan","married",
            "nodegree","re74","re75","re78")

dataset %>%
    group_by(treat)%>%
    select(one_of(confounders))%>%
    summarise_all(list(~ mean(., na.rm = TRUE)))

#Check if there are statistical differences between
#with t-test

continuous_confounders <- c("age","educ","re74","re75")
t.test(dataset$re74~dataset$treat)
t.test(dataset[,"re74"]~dataset[,"treat"])

lapply(continuous_confounders, function(variable){
            t.test(dataset[,variable]~dataset[,"treat"])})

##there are statistical differendes between groups

# estimate logit model
model_propensity <- glm(treat~re74+re75+age+educ+black+
                     hispan+nodegree+married, 
                    family = "binomial",
                    data=dataset)
summary(model_propensity)

install.packages("GGally")
library(GGally)
cot_matrix <- cor(dataset[,confounders])
ggally_table<-ggpairs(cot_matrix)
print(ggally_table)

#common support data frame
propensity_scores <- predict(model_propensity,type="response")

propensity_dataframe <- data.frame(propensity_score=propensity_scores,
                        treat=model_propensity$model$treat)

propensity_dataframe %>%
    ggplot(aes(x=propensity_score))+
    facet_wrap(~treat)+
    geom_histogram(binwidth=0.01)+
    xlab("Propensity Score")

#
install.packages("MatchIt")
library(MatchIt)

matching <- matchit(treat~re74+re75+age+educ+black+
                     hispan+nodegree+married,
                     data=dataset,
                     method = "nearest",
                     replace = TRUE,
                     discard = "both")
summary(matching)
matched_data <- match.data(matching)
matched_data %>%
    group_by(treat)%>%
    select(one_of(confounders))%>%
    summarise_all(list(~ mean(., na.rm = TRUE)))
#check if there are statistical differences between groups
lapply(continuous_confounders, function(variable){
            t.test(matched_data[,variable]~matched_data[,"treat"])})
#conclusion there is no statistical differences

model_logit_all <- lm(re78~treat+re74+re75+age+educ+black+
                     hispan+nodegree+married, 
                    data=dataset)
summary(model_logit_all)

model_logit <- lm(re78~treat+re74+re75+age+educ+black+
                     hispan+nodegree+married, 
                     data=matched_data)
summary(model_logit)
library(stargazer)
stargazer(model_logit_all,model_logit,type="text")

