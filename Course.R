setwd('/Users/bucci.gabriele/Documents/Kaplan/')
g<-read.csv(file='simulated HF mort data for GMPH (1K) final.csv',header=TRUE,sep=',')
dim(g)
g[1:20,]
library(survival)
library(ggplot2)

gender <- as.factor(g[,"gender"]) # R calls categorical variables factors
fu_time <- g[,"fu_time"] # continuous variable (numeric) 
death <- g[,"death"] # binary variable (numeric) 

km_fit <- survfit(Surv(fu_time, death) ~ 1)

plot(km_fit)

summary(km_fit, times = c(1:7,30,60,90*(1:10))) 


km_gender_fit <- survfit(Surv(fu_time, death) ~ gender) 

plot(km_gender_fit)

survdiff(Surv(fu_time, death) ~ gender, rho=0)

age<-g[,"age"]
Aged<-ifelse(g$age >= 65, yes = 1,no = 0)
table(age,Aged, exclude = NULL)
km_age_fit <- survfit(Surv(fu_time, death) ~ Aged) 
plot(km_age_fit)
survdiff(Surv(fu_time, death) ~ Aged, rho=0)

#The COX hazard ratio

install.packages("survival")

library(survival)
install.packages("survminer")
library(survminer)
#By AGE (continuous)
cox <- coxph(Surv(fu_time, death) ~ age, data = g) # take variables straight from g
summary(cox)
#By ethnicity (categorical)
ethnicgroup <- factor(g[,"ethnicgroup"]) # can also use “as.factor” rather than “factor”
fu_time <- g[,"fu_time"]
death <- g[,"death"]

cox <- coxph(Surv(fu_time, death) ~ ethnicgroup)
summary(cox)
##assigning NA to a new category

levels(ethnicgroup)<-c(levels(ethnicgroup),"8") # add level 8 to the factor
ethnicgroup[is.na(ethnicgroup)] <- "8" # Change NA to "None"
cox <- coxph(Surv(fu_time, death) ~ ethnicgroup)
summary(cox)

summary(g$age)
summary(g$prior_dnas)
table(g$copd,exclude = NULL)
table(g$ethnicgroup,exclude = NULL)
table(g$gender,exclude = NULL)

copd <- as.factor(g[,"copd"]) # R calls categorical variables factors
prior_dnas <- g[,"prior_dnas"] # continuous variable (numeric) 

cox <- coxph(Surv(fu_time, death) ~ age + gender + copd + prior_dnas + ethnicgroup)

summary(cox)
gender


quintile <- as.factor(g[,"quintile"]) # R calls categorical variables factors
quintile <- relevel(quintile, ref = "1") # make the reference category quintile=1

cox <- coxph(Surv(fu_time, death) ~ age + gender + copd + quintile + ethnicgroup)

summary(cox)

quintile_5groups <- g[,'quintile'] 

quintile_5groups[quintile_5groups==0] <- NA # set the zeroes to missing 

quintile_5groups <- factor(quintile_5groups) 

table(quintile_5groups, exclude=NULL) 

cox <- coxph(Surv(fu_time, death) ~ age + gender + copd + quintile_5groups + ethnicgroup) 

summary(cox) 

#cox proportionality assumption test

#cox.zph(fit, transform="km", global=TRUE)

fit <- coxph(Surv(fu_time, death) ~ gender) # fit the desired model

temp <- cox.zph(fit)# apply the cox.zph function to the desired model

print(temp) # display the results

plot(temp) # plot the curves
