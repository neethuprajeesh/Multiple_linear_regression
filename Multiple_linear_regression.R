getwd()
#setting working directory at where we have the file to explore
setwd("C:/Users/praje/OneDrive/Desktop/Multiple Linear Regression")

getwd()

list.files()

# Creating dataframe of our  csv file
dfNRJ <- read.csv(file = "student_performance.csv", header = TRUE)

# Data Preprocessing and Exploration
# 2. Plot the histogram of the Performance_Index variable
hist(dfNRJ$Performance_Index)

# 3.Generate scatter-plots between any two of the independent variables and the target variable.
# scatterplot  showing the  relationship between independent variable study_intensity and dependent variable performance_index
plot(dfNRJ$Study_Intensity,dfNRJ$Performance_Index)

# scatterplot  showing the  relationship between independent variable Sleep_Hours and dependent variable performance_index
plot(dfNRJ$Sleep_Hours,dfNRJ$Performance_Index)

# Regression Analysis
# 4 . Sampling
# Sampling - n is the number of total observations
n <- nrow(dfNRJ)

#now we create a set of index values and they should be random.we are going to choose 70% data as training set and remaining 30% will be used for testing.And none of the sample values should repeat.
trainindex <- sample(n,as.integer(n*0.70), replace=FALSE)

# now lets create our train and test dataset
dfNRJ.train <- dfNRJ[trainindex, ]

dfNRJ.test <- dfNRJ[-trainindex, ]

# For our Multiple Linar Regression DV = performance_index and IVs = Hours_Studied,Practice_papers#,Study_Intensity, Previous_Scores, Sleep_Hours, Extracurricular,Gender,Parent_Education.
# MLR equation is performance_index = B0+B1*Hours_Studied+B2*Practice_papers+B3*Study_Intensity+B4* Previous_Scores+B5* Sleep_Hours+B6*Extracurricular+B7*Gender+B8*Parent_Education.
# let us fit a multiple linear regression model for the DV and IVs
lm.fit <- lm (Performance_Index ~ Hours_Studied+Practice_Papers+Study_Intensity+Previous_Scores+Sleep_Hours+ Extracurricular+Gender+Parent_Education , data = dfNRJ.train)

# now our model is an object, we can use summary function to see the characteristic
summary(lm.fit)


# 5 Multicollineariry
# a.From the above summary result we can analyze different factors and look for multicollinearity
# b.correlation matrix of all the numeric independent variables
# first let us create a variable with all numeric independent variables
numeric_vars <- dfNRJ.train[, c("Hours_Studied", "Practice_Papers", "Study_Intensity", "Previous_Scores", "Sleep_Hours")]

# correlation matrix
cor_matrix <- cor(numeric_vars, use = "complete.obs")

#To see the correlation matrix
print(cor_matrix)


# To determine which highly correlated independent variable to drop first we can use the VIF value . One with highest VIF should be dropped first.
# for VIF function to work first we need to install a package which has VIF function. Let us install car package           
install.packages("car")
library(car)
#now let us see VIF values of all IVs
vif(lm.fit)

#Most problematic here is study_intensity  with VIF – 51.56. so let us drop it and re run the model 
lm.fit <- lm (Performance_Index ~ Hours_Studied+Practice_Papers+Previous_Scores+Sleep_Hours+ Extracurricular+Gender+Parent_Education , data = dfNRJ.train)

# Now let us check the vif for all IVs in new model-( without study_intensity)
vif(lm.fit)

#from the output  we can see all the VIF value is< 5 means no multicollinearity exist in our model.
# 7.to see the overall model finalized (final model) considered statistically significant we have to look at F ststistic and p value. summary fuction helps us to see this details 
summary(lm.fit)


#8. To comapare different sum of squares and see what the R-square tells about the final model we can use ANOVA function(gives all different sum of squares) along with summary output(has R-squared values) 
anova(lm.fit)

#9. to interpret the impact of each of the independent variables on the target variable in the final model we can use summary function to see all the details about corresponding coefficients for each independent variables. 
summary(lm.fit)


