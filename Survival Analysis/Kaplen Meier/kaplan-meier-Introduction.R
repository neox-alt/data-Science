# Create survival analysis dataset

data <- data.frame(
  month = c(2, 3, 6, 6, 7, 10, 15, 15, 16, 27, 30, 32),
  died  = c(1, 0, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1)
)

# Display dataset
print(data)

names(data)

#1 --> Death Occured 
#0 --> They have censored 

attach(data)
month
died
data


library(survival)
#fit the KM (survival) model for the data

km.model <- survfit(Surv(month,died)~1,type="kaplan-meier")
km.model


summary(km.model)

plot(km.model,conf.int = T
     ,xlab ="Time(months)",
     ylab ="%Alive=s(t)", main="KM-Model" ,
     las=1, mark.time = TRUE)
km.model
abline(h=0.5,col="red")

detach(data)
rm(data)



data2 <- data.frame(
  month = c(
    2, 3, 6, 6, 7, 10, 15, 15, 16, 27, 30, 32,
    1, 4, 5, 8, 9, 12, 14, 18, 20, 24, 28, 35
  ),
  
  died = c(
    1, 0, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1,
    1, 1, 0, 1, 0, 1, 1, 0, 1, 1, 0, 1
  ),
  
  over40 = c(
    rep(0, 12),
    rep(1, 12)
  )
)

# Display dataset
print(data2)
attach(data2)

km.model2 <- survfit(Surv(month,died)~over40,
                      type="kaplan-meier")

summary(km.model2)

plot(km.model2,conf.int = F
     ,xlab ="Time(months)",
     ylab ="%Alive=s(t)", main="KM-Model" ,
     col=c("red","blue"),las=1,lwd=2, mark.time = TRUE)



# we want to check whether there is a significant difference between 2 


#so we do the log rank test 
#H0 = Survival in two groups is same
#H1 = under 40 groups differ
survdiff(Surv(month,died)~over40)

# p=0.5 we fail to reject the null hypothesis
