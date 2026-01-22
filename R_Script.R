library(vcd)
library(readxl)
library(dplyr)
library(readxl)
data <- read_excel("F00013251-WVS_Wave_7_Jordan_ExcelTxt_v5.0.xlsx")
data <- data.frame(data)
attach(data)

##_________________________________________________________________________________________________________
# Names the response and explanatories variables
####the response variable:
colnames(data)[167]<-"Secure in neighborhood"
##the explanatories:
colnames(data)[168]<-"Robberies"
colnames(data)[169]<-"Alcohol consumed in the streets"
colnames(data)[170]<-"Police or military interfere with peopleâ€™s private life"
colnames(data)[171]<-"Racist behavior"
colnames(data)[172]<-"Drug sale in streets"
colnames(data)[173]<-"Street violence and fights"
colnames(data)[174]<-"Sexual harassment"
colnames(data)[177]<-"Carried a knife, gun or other weapon"
colnames(data)[180]<-"Respondent was victim of a crime during the past year"
colnames(data)[181]<-"Respondent.s family was victim of a crime during last year"
colnames(data)[294]<-"Gender"
colnames(data)[296]<-"Age"
colnames(data)[311]<-"Educational level"
colnames(data)[305]<-"Place of residence"
##______________________________________________________________________________________________________
# Create the contingency table for Robberies and Secure in neighborhood
Robberies <-table(data$Robberies,data$`Secure in neighborhood`)

# Add margins to the table
Robberies_sum <- addmargins(Robberies)
Robberies_sum

# Calculate percentages
percentage_Robberies <- (Robberies_sum/sum(Robberies))*100
percentage_Robberies <- format(percentage_Robberies, digits = 2, nsmall = 2)
percentage_Robberies

# Perform Chi-squared test
chisq_result_Robberies <- chisq.test(Robberies)
print(chisq_result_Robberies)

# Calculate uncertainty coefficient
uncertainty_coeff_Robberies<- assocstats(Robberies)
uncertainty_coeff_Robberies

########################################################################
# Perform the Chi-square test and get expected frequencies
chisq_test_result_Robberies <- chisq.test(Robberies)
print(chisq_test_result_Robberies)


# Check expected frequencies specifically
expected_frequencies_Robberies <- chisq_test_result_Robberies$expected
print(expected_frequencies_Robberies)

# Check if any expected frequencies are less than 5
if (any(expected_frequencies_Robberies < 5)) {
  cat("Warning: Some expected frequencies are less than 5.\n")
} else {
  cat("All expected frequencies are 5 or more.\n")
}

# Count the number of expected frequencies less than 5
num_frequencies_less_than_5_Robberies <- sum(expected_frequencies_Robberies < 5)
total_frequencies_Robberies <- length(expected_frequencies_Robberies)
total_frequencies_Robberies

# Calculate the percentage of expected frequencies less than 5
percentage_less_than_5_Robberies <- (num_frequencies_less_than_5_Robberies / total_frequencies_Robberies) * 100
cat("Number of expected frequencies less than 5 for Robberies groups:", num_frequencies_less_than_5_Robberies, "\n")
cat("Percentage of expected frequencies less than 5 for Robberies groups:", percentage_less_than_5_Robberies, "%\n")

############################################################
#the percentage of cells is 48% that is more than 20 %
#  Combine cols and rows
data$Robberies <- ifelse(data$Robberies %in% c("Don't know", "Not at all frequently"), "Not at all frequently", data$Robberies)
data$combined_security <- ifelse(data$`Secure in neighborhood` %in% c("Not at all secure", "Not very secure", "Don't know"), "Not secure", data$`Secure in neighborhood`)

# Create a new table with the collapsed categories
newRobberies <- table(data$Robberies, data$combined_security)

# Add margins to the table
newRobberies_sum <- addmargins(newRobberies)
newRobberies_sum

####testing the independence using chi square:
# Perform chi-square test
chisq_result_newRobberies <- chisq.test(newRobberies_sum)
chisq_result_newRobberies

#first we will check assumptions:
#n=1203 large

#expected freq table:
expected_frequencies_newRobberies <- chisq_result_newRobberies$expected
print(round(expected_frequencies_newRobberies, 2)) 

###as the p-value is too small we reject the null hypothesis 
#there is sign. dependence between Sexual harassment  & feeling Secure in neighborhood
#So in this case we need to use measures of association to describe the relationship. 
#then we will use gamma as its 3*3 table:

# Install and load the necessary package
install.packages("DescTools")  # Only run this once
library(DescTools)

# Assuming newRobberies_sum is your contingency table
gamma_stat_newRobberies_sum <- GoodmanKruskalGamma(newRobberies_sum, conf.level = 0.95)
print(gamma_stat_newRobberies_sum)

#Conditional 2-way contingency table between Secure in neighborhood and Robberies
conditional_prob_newRobberies <- prop.table(newRobberies, margin = 1)
print(conditional_prob_newRobberies)

conditional_percent_newRobberies <- conditional_prob_newRobberies * 100
print(conditional_percent_newRobberies)

col_totals <- rowSums(conditional_percent_newRobberies)
conditional_percent_with_totals_newRobberies <- cbind(conditional_percent_newRobberies, Total = col_totals)
print(conditional_percent_with_totals_newRobberies)


##________________________________________________________________________________________________
# Create the contingency table for Alcohol consumed in the streets and Secure in neighborhood
Alcohol_consumed <-table( data$`Alcohol consumed in the streets`,data$`Secure in neighborhood`)

# Add margins to the table
Alcohol_consumed_sum <- addmargins(Alcohol_consumed)
Alcohol_consumed_sum

# Calculate percentages
percentage_Alcohol_consumed <- (Alcohol_consumed_sum/sum(Alcohol_consumed))*100
percentage_Alcohol_consumed <- format(percentage_Alcohol_consumed, digits = 2, nsmall = 2)
percentage_Alcohol_consumed

# Perform Chi-squared test
chisq_result_Alcohol_consumed <- chisq.test(Alcohol_consumed)
print(chisq_result_Alcohol_consumed)

# Calculate uncertainty coefficient
uncertainty_coeff_Alcohol_consumed<- assocstats(Alcohol_consumed)
uncertainty_coeff_Alcohol_consumed

########################################################################
# Perform the Chi-square test and get expected frequencies
chisq_test_result_Alcohol_consumed <- chisq.test(Alcohol_consumed)
print(chisq_test_result_Alcohol_consumed)


# Check expected frequencies specifically
expected_frequencies_Alcohol_consumed <- chisq_test_result_Alcohol_consumed$expected
print(expected_frequencies_Alcohol_consumed)

# Check if any expected frequencies are less than 5
if (any(expected_frequencies_Alcohol_consumed < 5)) {
  cat("Warning: Some expected frequencies are less than 5.\n")
} else {
  cat("All expected frequencies are 5 or more.\n")
}

# Count the number of expected frequencies less than 5
num_frequencies_less_than_5_Alcohol_consumed <- sum(expected_frequencies_Alcohol_consumed < 5)
total_frequencies_Alcohol_consumed <- length(expected_frequencies_Alcohol_consumed)
total_frequencies_Alcohol_consumed

# Calculate the percentage of expected frequencies less than 5
percentage_less_than_5_Alcohol_consumed <- (num_frequencies_less_than_5_Alcohol_consumed / total_frequencies_Alcohol_consumed) * 100
cat("Number of expected frequencies less than 5 for Alcohol consumed groups:", num_frequencies_less_than_5_Alcohol_consumed, "\n")
cat("Percentage of expected frequencies less than 5 for Alcohol consumed groups:", percentage_less_than_5_Alcohol_consumed, "%\n")

############################################################
#the percentage of cells is 48% that is more than 20 %
#  Combine cols and rows
data$`Alcohol consumed in the streets` <- ifelse(data$`Alcohol consumed in the streets` %in% c("Don't know", "Not at all frequently"), "Not at all frequently", data$`Alcohol consumed in the streets`)
data$combined_security <- ifelse(data$`Secure in neighborhood` %in% c("Not at all secure", "Not very secure", "Don't know"), "Not secure", data$`Secure in neighborhood`)

# Create a new table with the collapsed categories
newAlcohol_consumed <- table(data$`Alcohol consumed in the streets`, data$combined_security)

# Add margins to the table
newAlcohol_consumed_sum <- addmargins(newAlcohol_consumed)
newAlcohol_consumed_sum

####testing the independence using chi square:
# Perform chi-square test
chisq_result_newAlcohol_consumed_sum <- chisq.test(newAlcohol_consumed_sum)
chisq_result_newAlcohol_consumed_sum

#first we will check assumptions:
#n=1203 large

#expected freq table:
expected_frequencies_newAlcohol_consumed <- chisq_result_newAlcohol_consumed_sum$expected
print(round(expected_frequencies_newAlcohol_consumed, 2)) 

###as the p-value is too small we reject the null hypothesis 
#there is sign. dependence between Sexual harassment  & feeling Secure in neighborhood
#So in this case we need to use measures of association to describe the relationship. 
#then we will use gamma as its 3*3 table:

# Assuming newAlcohol_consumed is your contingency table
gamma_stat_newAlcohol_consumed_sum <- GoodmanKruskalGamma(newAlcohol_consumed_sum, conf.level = 0.95)
print(gamma_stat_newAlcohol_consumed_sum)

#Conditional 2-way contingency table between Secure in neighborhood and Robberies
conditional_prob_newAlcohol_consumed <- prop.table(newAlcohol_consumed, margin = 1)
print(conditional_prob_newAlcohol_consumed)

conditional_percent_newAlcohol_consumed <- conditional_prob_newAlcohol_consumed * 100
print(conditional_percent_newAlcohol_consumed)

col_totals <- rowSums(conditional_percent_newAlcohol_consumed)
conditional_percent_with_totals_newAlcohol_consumed <- cbind(conditional_percent_newAlcohol_consumed, Total = col_totals)
print(conditional_percent_with_totals_newAlcohol_consumed)


##________________________________________________________________________________________________
# Create the contingency table for Racist behavior and Secure in neighborhood
Racist_behavior <-table( data$`Racist behavior`,data$`Secure in neighborhood`)

# Add margins to the table
Racist_behavior_sum <- addmargins(Racist_behavior)
Racist_behavior_sum

# Calculate percentages
percentage_Racist_behavior <- (Racist_behavior_sum/sum(Alcohol_consumed))*100
percentage_Racist_behavior<- format(percentage_Racist_behavior, digits = 2, nsmall = 2)
percentage_Racist_behavior

# Perform Chi-squared test
chisq_result_Racist_behavior <- chisq.test(Racist_behavior)
print(chisq_result_Racist_behavior)

# Calculate uncertainty coefficient
uncertainty_coeff_Racist_behavior<- assocstats(Racist_behavior)
uncertainty_coeff_Racist_behavior

########################################################################
# Perform the Chi-square test and get expected frequencies
chisq_test_result_Racist_behavior <- chisq.test(Racist_behavior)
print(chisq_test_result_Racist_behavior)


# Check expected frequencies specifically
expected_frequencies_Racist_behavior <- chisq_test_result_Racist_behavior$expected
print(expected_frequencies_Racist_behavior)

# Check if any expected frequencies are less than 5
if (any(expected_frequencies_Racist_behavior < 5)) {
  cat("Warning: Some expected frequencies are less than 5.\n")
} else {
  cat("All expected frequencies are 5 or more.\n")
}

# Count the number of expected frequencies less than 5
num_frequencies_less_than_5_Racist_behavior <- sum(expected_frequencies_Racist_behavior < 5)
total_frequencies_Racist_behavior <- length(expected_frequencies_Racist_behavior)
total_frequencies_Racist_behavior

# Calculate the percentage of expected frequencies less than 5
percentage_less_than_5_Racist_behavior <- (num_frequencies_less_than_5_Racist_behavior / total_frequencies_Racist_behavior) * 100
cat("Number of expected frequencies less than 5 for Racist behavior groups:", num_frequencies_less_than_5_Racist_behavior, "\n")
cat("Percentage of expected frequencies less than 5 for Racist behavior groups:", percentage_less_than_5_Racist_behavior, "%\n")

############################################################
#the percentage of cells is 48% that is more than 20 %
#  Combine cols and rows
data$`Racist behavior` <- ifelse(data$`Racist behavior` %in% c("Don't know", "Not at all frequently"), "Not at all frequently", data$`Racist behavior`)
data$combined_security <- ifelse(data$`Secure in neighborhood` %in% c("Not at all secure", "Not very secure", "Don't know"), "Not secure", data$`Secure in neighborhood`)

# Create a new table with the collapsed categories
newRacist_behavior <- table(data$`Racist behavior`, data$combined_security)

# Add margins to the table
newRacist_behavior_sum <- addmargins(newRacist_behavior)
newRacist_behavior_sum

####testing the independence using chi square:
# Perform chi-square test
chisq_result_newRacist_behavior_sum <- chisq.test(newRacist_behavior_sum)
chisq_result_newRacist_behavior_sum

#first we will check assumptions:
#n=1203 large

#expected freq table:
expected_frequencies_newRacist_behavior <- chisq_result_newRacist_behavior_sum$expected
print(round(expected_frequencies_newRacist_behavior, 2)) 

###as the p-value is too small we reject the null hypothesis 
#there is sign. dependence between Sexual harassment  & feeling Secure in neighborhood
#So in this case we need to use measures of association to describe the relationship. 
#then we will use gamma as its 3*3 table:

# Assuming newAlcohol_consumed is your contingency table
gamma_stat_newRacist_behavior_sum <- GoodmanKruskalGamma(newRacist_behavior_sum, conf.level = 0.95)
print(gamma_stat_newRacist_behavior_sum)

#Conditional 2-way contingency table between Secure in neighborhood and Robberies
conditional_prob_newRacist_behavior <- prop.table(newRacist_behavior, margin = 1)
print(conditional_prob_newRacist_behavior)

conditional_percent_newRacist_behavior <- conditional_prob_newRacist_behavior * 100
print(conditional_percent_newRacist_behavior)

col_totals <- rowSums(conditional_percent_newRacist_behavior)
conditional_percent_with_totals_newRacist_behavior <- cbind(conditional_percent_newRacist_behavior, Total = col_totals)
print(conditional_percent_with_totals_newRacist_behavior)

##________________________________________________________________________________________________
# Create the contingency table for fights and Secure in neighborhood
fights <-table(data$`Street violence and fights`,data$`Secure in neighborhood`)

# Add margins to the table
fights_sum <- addmargins(fights)
fights_sum

# Calculate percentages
percentage_fights <- (fights_sum/sum(fights))*100
percentage_fights <- format(percentage_fights, digits = 2, nsmall = 2)
percentage_fights

# Perform Chi-squared test
chisq_result_fights <- chisq.test(fights)
print(chisq_result_fights)

# Calculate uncertainty coefficient
uncertainty_coeff_fights<- assocstats(fights)
uncertainty_coeff_fights

########################################################################
# Perform the Chi-square test and get expected frequencies
chisq_test_result_fights <- chisq.test(fights)
print(chisq_test_result_fights)


# Check expected frequencies specifically
expected_frequencies_fights <- chisq_test_result_fights$expected
print(expected_frequencies_fights)

# Check if any expected frequencies are less than 5
if (any(expected_frequencies_fights < 5)) {
  cat("Warning: Some expected frequencies are less than 5.\n")
} else {
  cat("All expected frequencies are 5 or more.\n")
}

# Count the number of expected frequencies less than 5
num_frequencies_less_than_5_fights <- sum(expected_frequencies_fights < 5)
total_frequencies_fights <- length(expected_frequencies_fights)
total_frequencies_fights

# Calculate the percentage of expected frequencies less than 5
percentage_less_than_5_fights <- (num_frequencies_less_than_5_fights / total_frequencies_fights) * 100
cat("Number of expected frequencies less than 5 for fights groups:", num_frequencies_less_than_5_fights, "\n")
cat("Percentage of expected frequencies less than 5 for fights groups:", percentage_less_than_5_fights, "%\n")

############################################################
#the percentage of cells is 52% that is more than 20 %
#  Combine cols and rows
data$`Street violence and fights` <- ifelse(data$`Street violence and fights` %in% c("Don't know", "Not at all frequently"), "Not at all frequently", data$`Street violence and fights`)
data$combined_security <- ifelse(data$`Secure in neighborhood` %in% c("Not at all secure", "Not very secure", "Don't know"), "Not secure", data$`Secure in neighborhood`)

# Create a new table with the collapsed categories
newfights <- table(data$`Street violence and fights` , data$combined_security)

# Add margins to the table
newfights_sum <- addmargins(newfights)
newfights_sum

####testing the independence using chi square:
# Perform chi-square test
chisq_result_newfights_sum <- chisq.test(newfights_sum)
chisq_result_newfights_sum

#first we will check assumptions:
#n=1203 large

#expected freq table:
expected_frequencies_newfights <- chisq_result_newfights_sum$expected
print(round(expected_frequencies_newfights, 2)) 

###as the p-value is too small we reject the null hypothesis 
#there is sign. dependence between Sexual harassment  & feeling Secure in neighborhood
#So in this case we need to use measures of association to describe the relationship. 
#then we will use gamma as its 3*3 table:

# Assuming newRobberies_sum is your contingency table
gamma_stat_newfights_sum <- GoodmanKruskalGamma(newfights_sum, conf.level = 0.95)
print(gamma_stat_newfights_sum)

#Conditional 2-way contingency table between Secure in neighborhood and Robberies
conditional_prob_newfights <- prop.table(newfights, margin = 1)
print(conditional_prob_newfights)

conditional_percent_newfights <- conditional_prob_newfights * 100
print(conditional_percent_newfights)

col_totals <- rowSums(conditional_percent_newfights)
conditional_percent_with_totals_newfights <- cbind(conditional_percent_newfights, Total = col_totals)
print(conditional_percent_with_totals_newfights)

#______________________________________________________________________________________________________
# Create the contingency table for harassment and Secure in neighborhood

two_wayHarass<-table("Sexual harassment"=data$`Sexual harassment`,"Secure in neighborhood"=data$`Secure in neighborhood`)

# Add margins to the table
Harass_sum <- addmargins(two_wayHarass)
Harass_sum

####testing the independence using chi square:
# Perform chi-square test
chi_square_test5 <- chisq.test(Harass_sum)
print(chi_square_test5)
#first we will check assumptions:
#n=1203 large

#expected freq table:
two_wayHarassexp <- chi_square_test5$expected
print(round(two_wayHarassexp, 2)) 

# Check if any expected frequencies are less than 5 manually
#the percantage of cells is 60% that is more than 20 %


#  Combine cols and rows
data$combined_harassment <- ifelse(data$`Sexual harassment` %in% c("Don't know", "Not at all frequently"), "Not at all frequently", data$`Sexual harassment`)
data$combined_security <- ifelse(data$`Secure in neighborhood` %in% c("Don't know", "Not at all secure"), "not at all Secure", data$`Secure in neighborhood`)

# Create a new table with the collapsed categories
new_two_wayHarass <- table("Sexual harassment" = data$combined_harassment, "Secure in neighborhood" = data$combined_security)

# Add margins to the table
newHarass_sum <- addmargins(new_two_wayHarass)
newHarass_sum

####testing the independence using chi square:
# Perform chi-square test
newchi_square_test5 <- chisq.test(newHarass_sum)

#first we will check assumptions:
#n=1203 large

#expected freq table:
newtwo_wayHarassexp <- newchi_square_test5$expected

print(round(newtwo_wayHarassexp, 2)) 
####still didn't solve the problem:######################################################################

#  Combine cols and rows
data$combined2_harassment <- ifelse(data$`combined_harassment` %in% c("Quite frequently", "Very Frequently"), "Frequently Harassment", data$`combined_harassment`)
data$combined2_security <- ifelse(data$`combined_security` %in% c("not at all Secure", "Not very secure"), "Not secure", data$`combined_security`)

# Create a new table with the collapsed categories
new2_two_wayHarass <- table("Sexual harassment" = data$combined2_harassment, "Secure in neighborhood" = data$combined2_security)
new22two_wayHarass <- new2_two_wayHarass[c(2:nrow(new2_two_wayHarass), 1), ]

# Add margins to the table
new2Harass_sum <- addmargins(new22two_wayHarass)
new2Harass_sum

####testing the independence using chi square:
# Perform chi-square test
new2chi_square_test5 <- chisq.test(new2Harass_sum)

#first we will check assumptions:
#n=1203 large

#expected freq table:
new2two_wayHarassexp <- new2chi_square_test5$expected
print(round(new2two_wayHarassexp, 2)) 

print(new2chi_square_test5)
###as the p-value is too small we reject the null hypothesis 
#there is sign. dependence between Sexual harassment  & feeling Secure in neighborhood
#So in this case we need to use measures of association to describe the relationship. 
#then we will use gamma as its 3*3 table:

# Assuming new2Harass_sum is your contingency table
gamma_stat <- GoodmanKruskalGamma(new2Harass_sum, conf.level = 0.95)

# Print the result
print(gamma_stat)

##########################################################code######################
if (any(two_wayHarassexp < 5)) {
  cat("Warning: Some expected frequencies are less than 5.\n")
} else {
  cat("All expected frequencies are 5 or more.\n")
}

# Count the number of expected frequencies less than 5
num_frequencies_less_than_5_Harass <- sum(two_wayHarassexp < 5)
total_frequencies_Harass <- length(two_wayHarassexp)
total_frequencies_Harass

# Calculate the percentage of expected frequencies less than 5
percentage_less_than_5_Harass <- (num_frequencies_less_than_5_Harass / total_frequencies_Harass) * 100
cat("Number of expected frequencies less than 5 for sexual harassment groups:", num_frequencies_less_than_5_Harass, "\n")
cat("Percentage of expected frequencies less than 5 for sexual harassment groups:", percentage_less_than_5_Harass, "\n")

# Assuming newRobberies_sum is your contingency table
gamma_stat_harassment_sum <- GoodmanKruskalGamma(new2Harass_sum, conf.level = 0.95)
print(gamma_stat_harassment_sum)

#Conditional 2-way contingency table between Secure in neighborhood and Robberies
conditional_prob_harassment <- prop.table(new2_two_wayHarass, margin = 1)
print(conditional_prob_harassment)

conditional_percent_harassment <- conditional_prob_harassment * 100
print(conditional_percent_harassment)

col_totals <- rowSums(conditional_percent_harassment)
conditional_percent_with_totals_harassment <- cbind(conditional_percent_harassment, Total = col_totals)
print(conditional_percent_with_totals_harassment)

#_____________________________________________________________________________________
# Create the contingency table for Gender and Secure in neighborhood
two_wayGender<-table(data$Gender,data$`Secure in neighborhood`)
# Add margins to the table
Gender_sum <- addmargins(two_wayGender)
Gender_sum

####testing the independence using chi square:
# Perform chi-square test
chi_square_test6 <- chisq.test(Gender_sum)

#first we will check assumptions:
#n=1203 large

#expected freq table:
two_wayGenderexp <- chi_square_test6$expected

print(round(two_wayGenderexp, 2))  ##as there is no more than 20% on exp. freq. tables less than 5
## we can use chi square test

# View the results after Performing chi-square test
print(chi_square_test6)

## as p-value is large we dont reject the null hypothsis 
##gender and feeling Secure in neighborhood are indep.

######################################################################################

# Check if any expected frequencies are less than 5
if (any(two_wayGenderexp < 5)) {
  cat("Warning: Some expected frequencies are less than 5.\n")
} else {
  cat("All expected frequencies are 5 or more.\n")
}

# Count the number of expected frequencies less than 5
num_frequencies_less_than_5_Gender <- sum(two_wayGenderexp < 5)
total_frequencies_Gender <- length(two_wayGenderexp)
total_frequencies_Gender

# Calculate the percentage of expected frequencies less than 5
percentage_less_than_5_Gender <- (num_frequencies_less_than_5_Gender / total_frequencies_Gender * 100)
cat("Number of expected frequencies less than 5 for Gender groups:", num_frequencies_less_than_5_Gender, "\n")
cat("Percentage of expected frequencies less than 5 for Gender groups:", percentage_less_than_5_Gender, "\n")

##########################################################################################
# Assuming newRobberies_sum is your contingency table
gamma_stat_Gender_sum <- GoodmanKruskalGamma(Gender_sum, conf.level = 0.95)
print(gamma_stat_Gender_sum)

#Conditional 2-way contingency table between Secure in neighborhood and Robberies
conditional_prob_Gender <- prop.table(two_wayGender, margin = 1)
print(conditional_prob_Gender)

conditional_percent_Gender <- conditional_prob_Gender * 100
print(conditional_percent_Gender)

col_totals <- rowSums(conditional_percent_Gender)
conditional_percent_with_totals_Gender <- cbind(conditional_percent_Gender, Total = col_totals)
print(conditional_percent_with_totals_Gender)

################################################################################
# Re-code Age
data$Age <- ifelse(data$Age <= 30, "Young", 
                   ifelse(data$Age <= 50, "Middle-aged", "Old"))
library(MASS)
library(vcdExtra)
table_age <-  xtabs( ~ data$`Carried a knife, gun or other weapon`+data$`Secure in neighborhood` + Age, data = data) 
table_gender <-  xtabs( ~ data$`Sexual harassment`+data$`Secure in neighborhood` + data$Gender, data = data) 

mutual_independence_model2 <- loglm(~ data$`Secure in neighborhood` + data$`Carried a knife, gun or other weapon` + Age, data = table_age)
anova(mutual_independence_model2, saturated_model2)
saturated_model2 <- loglm(~ data$`Secure in neighborhood` * data$`Carried a knife, gun or other weapon` * Age, data = table_age)
model_joint_indep2 <- loglm(~ Age + data$`Carried a knife, gun or other weapon`  *data$`Secure in neighborhood` , data = table_age)
anova(model_joint_indep2, saturated_model2)
conditional_independence_model2 <- loglm(~ data$`Secure in neighborhood` * Age + data$`Carried a knife, gun or other weapon` * Age, data = table_age)
anova(conditional_independence_model2, saturated_model2)



mutual_independence_model3 <- loglm(~ data$`Secure in neighborhood` + data$`Sexual harassment` + data$Gender, data = table_gender)
anova(mutual_independence_model3, saturated_model3)
saturated_model3 <- loglm(~ data$`Secure in neighborhood` * data$`Sexual harassment` * data$Gender, data = table_gender)
model_joint_indep3 <- loglm(~ data$Gender + data$`Sexual harassment`  *data$`Secure in neighborhood` , data = table_gender)
anova(model_joint_indep3, saturated_model3)




