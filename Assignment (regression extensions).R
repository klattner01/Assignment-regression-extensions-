library(ggplot2)
library(lmtest)
library(MASS)

setwd("C:/Users/kaitl/OneDrive/Documents/00-Hamline/2026 spring classes/business analytics")
getwd()
#plot wage against age and evaluate whether a linear or quadratic model
#would better capture the relationship.


wage_data <- wages_data_assignment_regression
# assign data

ggplot(wage_data, aes(x = Age, y = Wage))+
  geom_point(alpha = .5) +
  geom_smooth(method = "lm", se = FALSE)+
  labs(
    title = "Wage vs Age (linear)",
    x = "Age",
    y = "Wage",
    theme_minimal)
# linear regression model

ggplot(wage_data, aes(x = Age, y = Wage))+
  geom_point(alpha = .5) +
  geom_smooth(method = "lm", 
              formula = y ~ x + I(x^2),
              se = FALSE)+
  labs(
    title = "Wage vs Age (quadratic)",
    x = "Age",
    y = "Wage",
    theme_minimal)
# quadratic regression model

#the quadratic regression seems to align better with the data compared 
#to the linear regression. It better represents the trend that wages tend
#lower between ages 20-30 and then rise steadily peaking around age 50 and 
#then declining steadily between age 50 and 70+). the linear regression 
#shows a more steady incline that doesn't properly represent the data.


# estimate a multiple regression model of wage using age and education as 
#independent (X) variables; assume a standard linear relationship between wage and age.

model_linear_regression <- lm(Wage ~ Age + Educ, data = wage_data)
summary(model_linear_regression) #models using linear regression 
# these results show that age is not a significant indicator/ predictor of wage
# but education is. 



# estimate a multiple regression model of wage using age and education as 
#independent (X) variables; this time fit age using a quadratic relationship. 
#verify your choice from part a. by comparing the distributions of residuals and
#the goodness of fit between the models in part b and c. 

model_quadratic_regression_age <- lm( Wage ~ Age + I(Age^2) +
                                        Educ, data= wage_data) # models using a quadratic equation 
summary(model_quadratic_regression_age)



#use the appropriate model to predict hourly wages for someone with 16 years of 
#education and age equal 30, 50, or 70.

Age_educ_data <- data.frame(
  Age = c(30, 50, 70),
  Educ = c(16,16,16))
#select variables age 30, 50, 70 and education of 16.
predicted_wages <- predict(model_quadratic_regression_age,
                           newdata = Age_educ_data)
#predict wages based on given requirements 
predicted_wages
#show data

# age 30 -> 25.85
# age 50 -> 31.54
# age 70 -> 26.56

#According to the model, at what age will someone with 16 years of education 
#attain the highest wages?

age_educ_data_2 <- data.frame(
  Age = 20:70,
  Educ = 16)
#show predictions for age 20 -> 70
predicted_wages_2 <- predict(model_quadratic_regression_age,
                             newdata = age_educ_data_2)
#predicts wages based on quadratic regression 
age_educ_data_2$predicted_wage_2 <- predicted_wages_2
# adds predictions to the age data age 20-70 with 16 years of education
print(age_educ_data_2)
View(age_educ_data_2)
ggplot(age_educ_data_2, aes(x = Age, y = predicted_wage_2)) +
  geom_line(color = "pink", size = 1) +
  labs(
    title = "Predicted Wage vs Age (Education = 16 years)",
    x = "Age",
    y = "Predicited Wage")
# plot for visual 

#pt2

# plot rent against each of the three predictor variables and evaluate whether the
#relationship is best captured by a line or a curve. identify variables that may benefit
#from a log-transformation.

rent_data <- AnnArbor_data_assignment_regression



linear_regression_beds <- lm(Rent ~ Beds, data = rent_data)
summary(linear_regression_beds)
#beds are a signifcant indicator of rent

quadratic_regression_beds <- lm(Rent ~ Beds + I(Beds^2), data = rent_data)
summary(quadratic_regression_beds)
# beds are a significant indicator of rent but beds2 is not so adding quadratic term
# doesn't improve the fit.


linear_regression_bath <- lm(Rent ~ Baths, data = rent_data)
summary(linear_regression_bath)
#baths is a significant indicator of rent

quadratic_regression_baths <- lm(Rent ~ Baths + I(Baths^2), data = rent_data)
summary(quadratic_regression_baths)
#baths and Baths2 are not significant indicators of rent. 


linear_regression_sqft <- lm(Rent ~ Sqft, data = rent_data)
summary(linear_regression_sqft)
# square feet is a significant indicator of rent

quadratic_regression_sqft <- lm(Rent ~ Sqft + I(Sqft^2), data = rent_data)
summary(quadratic_regression_sqft)
#square feet and squre feet and square feet2 are significant indicators of rent


ggplot(rent_data, aes(x = Beds, y = Rent)) +
  geom_point(alpha = 0.6) +  
  geom_smooth(method = "lm", se = FALSE, color = "purple") +                     
  labs(title = "Rent vs Bedrooms", x = "Bedrooms", y = "Rent") 
# plots rent vs bedrooms and shows a linear and a quadratic regression.

ggplot(rent_data, aes(x = Baths, y = Rent)) +
  geom_point(alpha = 0.6) +  
  geom_smooth(method = "lm", se = FALSE, color = "purple") +                     
  labs(title = "Rent vs Bathrooms", x = "Bathrooms", y = "Rent") 
# plots rent vs bathrooms shows a linear and a quadratic regression

ggplot(rent_data, aes(x = Sqft, y = Rent)) +
  geom_point(alpha = 0.6) +  
  geom_smooth(method = "lm", se = FALSE, color = "purple") +                     
  geom_smooth(method = "lm", formula = y ~ x + I(x^2), se = FALSE, color = "pink") +  
  labs(title = "Rent vs Sqft", x = "Sqft", y = "Rent") 

# plot rent vs square feet shows a linear and quadratic regression

ggplot(rent_data, aes(x =log(Sqft), y = Rent))+
  geom_point(alpha = 0.6) +  
  geom_smooth(method = "lm", se = FALSE, color = "purple") + 
  labs(title = "Rent vs Log Sqft", x = "Bedrooms", y = "Rent") 
# Rent vs Squarefeet seems to benefit from log(sqft) 

# Estimate a multiple regression model (with any appropriate log-transformations)
#to predict rent for a 1,600 square-foot rental with 3 bedrooms and 2 bathrooms.

rent_model <- lm(Rent ~ Beds + Baths + log(Sqft), data = rent_data)
#multiple regression with Log(Sqft)
new_rent_unit <- data.frame(
  Beds = 3,
  Baths = 2,
  Sqft = 1600)
#given criteria 
predicted_rent <- predict(rent_model, newdata = new_rent_unit)
# predicts rent based on given critiera 
print(predicted_rent)
#predicted rent for a 3 bed, 2 bath, 1600 square ft is $1,540.38.

