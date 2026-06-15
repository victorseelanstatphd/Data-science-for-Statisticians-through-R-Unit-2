# Create a dataset
list1 = data.frame(
  ID = 1:6,
  Age = c(20, NA, 22, 21, NA, 23),
  Income = c(25000, 30000, NA, 28000, 27000, 29000),
  Marks = c(75, 80, 70, NA, 85, 90)
)

# View data
list1

#---------------1. Listwise Deletion ------------
# Count missing values in each column
colSums(is.na(list1))

# Remove rows with any NA ( List wise)
clean_data = na.omit(list1)

# View cleaned data
clean_data


# Before cleaning
nrow(list1)

# After cleaning
nrow(clean_data)



#-----------------Pairwise
pair1 <- data.frame(
  ID = 1:6,
  Age = c(20, NA, 22, 21, NA, 23),
  Income = c(25000, 30000, NA, 28000, 27000, 29000),
  Marks = c(75, 80, 70, NA, 85, 90)
)

pair1

# Correlation using pairwise deletion
cor_matrix = cor(pair1[,2:4], use = "pairwise.complete.obs")
cor_matrix


# Count non-missing pairs
pairs_complete = function(x, y) {
  sum(complete.cases(x, y))
}

pairs_complete(pair1$Age, pair1$Income)
pairs_complete(pair1$Age, pair1$Marks)
pairs_complete(pair1$Income, pair1$Marks)



#----------------mean imputation
# Sample data
marks = c(70, 75, NA, 80, 85, NA, 90)
marks
# Mean imputation
marks[is.na(marks)] = mean(marks, na.rm = TRUE)
marks

#is.na(marks): Creates a logical vector (TRUE/FALSE) 
#identifying where the missing values are.

#mean(marks, na.rm = TRUE): Calculates the arithmetic mean of all available, 
#non-missing data.

marks


#----------------------median inputation
income = c(15000, 18000, NA, 20000, 100000, NA)

# Median imputation
income[is.na(income)] = median(income, na.rm = TRUE)
income

c = median(income, na.rm = TRUE)
c
#--------------------mode imputation
gender = c("Male", "Female", NA, "Male", "Male", NA, "Female")

# Find mode
mode_val = names(sort(table(gender), decreasing = TRUE))[1]
mode_val

ta=sort(table(gender), decreasing = TRUE)
ta

# Mode imputation
gender[is.na(gender)] = mode_val

gender



#-----------------ex--------
impu1 =  data.frame(
  Age = c(20, NA, 22, 21, NA, 23),
  Income = c(25000, 30000, NA, 28000, 27000, 29000),
  Gender = c("M", "F", NA, "M", "M", NA)
)
impu1
# Mean for Age
impu1$Age[is.na(impu1$Age)] = mean(impu1$Age, na.rm = TRUE)
impu1$Age


# Median for Income
impu1$Income[is.na(impu1$Income)] = median(impu1$Income, na.rm = TRUE)
impu1$Income


# Mode for Gender
mode_gender = names(sort(table(impu1$Gender), decreasing = TRUE))[1]
mode_gender
impu1$Gender[is.na(impu1$Gender)] = mode_gender
impu1$Gender


impu1



#-------------------forwared fill
library(zoo)

temp = c(30, NA, NA, 32, 33, NA)

# Forward Fill
ffill = na.locf(temp)

ffill


#-----------------backfward
# Backward Fill
bfill = na.locf(temp, fromLast = TRUE)
bfill



#--------------linear Interpolation---
library(zoo)

temp = c(30, NA,34, 35, NA, 38, 40,NA );temp

# Linear Interpolation
interp = na.approx(temp)
interp



#------KNN Imputation in R-----
install.packages("VIM")
library(VIM)

# Sample data
data3 = data.frame(
  Age = c(20, 22, 21, 23, NA),
  Income = c(25000, 27000, NA, 29000, 28000),
  Marks = c(75, 80, 78, 85, 82)
)
data3
# Apply KNN Imputation
data_knn = kNN(data3, k = 3)
data_knn
#======================================
#remove that extra column
data_knn1 = kNN(data, k = 3, imp_var = FALSE)
data_knn1


#--------------regression
# Create data
datareg = data.frame(
  Age = c(18, 19, 20, 21, 22, 23),
  StudyHours = c(4, 5, 6, 7, 8, 9),
  Marks = c(65, 70, NA, 85, 90, NA)
)
datareg
# Split data
train = datareg[!is.na(datareg$Marks), ];train
test  = datareg[is.na(datareg$Marks), ];test

# Check names
names(train)

# Fit model
model = lm(Marks ~ Age + StudyHours, data = train)

# Predict Missing Values
predicted = predict(model, newdata = test)

# Replace Missing Values
datareg$Marks[is.na(datareg$Marks)] = predicted

datareg


#--------------------------Multiple imputation---------

install.packages("mice")
library(mice)

# Dataset
datamul = data.frame(
  Age = c(18, 19, 20, 21, 22, 23, 24, 25),
  StudyHours = c(4, 5, NA, 7, 8, NA, 6, NA),
  Marks = c(65, 70, NA, 85, 90, NA, 75, 80)
)
datamul
#pattern 
md.pattern(datamul)

# Perform Multiple Imputation
# m = number of imputed datasets
# method = pmm (Predictive Mean Matching)

imp = mice(datamul,
            m = 5,
            method = "pmm",
            seed = 123)
imp
print(imp$imp)

# Get One Completed Dataset
completed_data = complete(imp, 1)

print("First Completed Dataset:")
print(completed_data)

#  Run Regression on Imputed Data
fit = with(imp, lm(Marks ~ Age + StudyHours))
fit
# Pool the Results
pooled_result= pool(fit)
summary(pooled_result)



