# Script Name: 								Week6.R 

# Created on:									10.11.26 

# Author:									    ZHIYU ZHOU 

# Purpose:									  Data, t-tests and more plotting 

# Version:                    1.0 

# Notes:                      Headers, Initialisations and data preparation 


#1.2 Set up the R script 

cat("Welcome. \n The date today is", date()) 

install.packages("pastecs") 

library(pastecs) 

install.packages("WRS2") 

library(WRS2) 



#1.3 Load and prepare data 

data("airquality") 

Ozone <- airquality$Ozone 

Wind <- airquality$Wind 

Temperature <- airquality$Temp 

sum(!is.na(Wind)) 

sum(!is.na(Ozone)) 

sum(!is.na(Temperature)) 

#116<153=153 

#Ozone has the most invalid entries.  


#1.4 Load External Data files 

setwd("C:/Users/k26044921/OneDrive - King's College London") 

SpiderWide <- read.table("SpiderWide.dat", header = TRUE) 

SpiderLong <- read.table("SpiderLong.dat", header = TRUE) 

sapply(SpiderLong, class) 

sapply(SpiderWide, class) 

#Group is character, anxiety, picture and real is integer 



#2.1 Plotting data 

plot(Ozone,  
     
     type = "p",  
     
     col = "blue",  
     
     xlim = c(1, 153),  
     
     xlab = "length of variable") 



points(Wind, col = "red") 

points(Temperature, col = "green") 

legend("topright", 
       
       legend = c("Ozone", "Wind", "Temperature"), 
       
       col = c("blue", "red", "green"), 
       
       pch = 1) 



#2,2 Sampling and calculation 

SampleTemp1 <- sample(Temperature, 5, replace = TRUE) 

mean1 <- mean(SampleTemp1) 

SampleTemp2 <- sample(Temperature, 5, replace = TRUE) 

mean2 <- mean(SampleTemp2) 

sd2 <- sd(SampleTemp2) 

#mean1 and mean2 are not identical 

MeanWind1 =c() 

SdWind1=c() 


for (i in 1:10) { 
  
  SampleWind1 <- sample(Wind, 5, replace = TRUE) 
  
  MeanWind1[i] <- mean(SampleWind1) 
  
  SdWind1[i] <- sd(SampleWind1) 
  
} 

MeanWind2 =c() 

SdWind2=c() 

#Sample size 20, loop 200 times 

for (i in 1:200) { 
  
  SampleWind2 <- sample(Wind, size=20, replace = TRUE) 
  
  MeanWind2[i] <- mean(SampleWind2) 
  
  SdWind2[i] <- sd(SampleWind2) 
  
} 

hist(MeanWind2,  
     
     main = "Distribution of means",  
     
     xlab = "Mean Wind",  
     
     ylab = "frequency") 


# 2.3 Running t-tests

SpiderReduced <- SpiderWide[2:11, ]
t.test(SpiderReduced$picture,
       SpiderReduced$real, 
       paired = FALSE)

# t = -1.8249, df = 17.082, p-value = 0.08555


# 2.4 Quadratic Functions and Transformations

x <- seq(from = -20, to = 20, by = 0.02)

length(x)

#length x = 2001

y1 <- x^2 - 16

y2 <- 15*x - 3*x^2 - 5

y3 <- x^2 + 2*x +4

plot(x, y1,  
     
     type = "l",  
     
     col = "blue",  
     
     xlim = c(-20, 20),  
     
     ylim = c(-100, 150), 
     
     ylab = "quadratic functions y1, y2, y3") 

lines(x, y2, col = "red") 

lines(x, y3, col = "green") 

# y4: Flip y1 upside down
y4 <- - x^2 + 16

# y5: Shift y2 to the right by at least 1
y5 <- 15*(x-1) - 3*(x-1)^2 - 5

# y6: Shift y3 upwards by at least 1
y6 <- x^2 + 2*x +5

# new variables on the same graph

lines(x, y4, col = "yellow") 

lines(x, y5, col = "pink") 

lines(x, y6, col = "purple") 



# 1.2 [ii] Closing message. 

cat("Thank you.") 

