###Example: Box Plot for Outlier
# Sample data with outliers
data = c(12, 15, 14, 16, 18, 19, 17, 20, 21, 22, 100, 105)
data
boxplot(data,
        main = "Box Plot for Outlier Detection",
        ylab = "Values",
        col = "lightblue",
        border = "darkblue",
        pch = 19)

boxplot.stats(data)$out

#----------------- box plot multiple variables
# Multiple variables
df = data.frame(
  A = c(10,12,14,15,16,18,100),
  B = c(20,22,24,25,26,28,200)
)

boxplot(df,
        main = "Boxplot for Multiple Variables",
        col = c("lightblue","lightgreen"))


#Example 3
data = c(12,15,14,16,18,19,17,20,21,22,100)

boxplot(data)
boxplot.stats(data)$out

#--------------------Scatter Plot------------------
# Example data
x = c(1, 2, 3, 4, 5, 16, 7)
y = c(2, 4, 5, 4, 5, 37, 8)

plot(x, y,
     main = "Scatter Plot Showing Outlier",
     xlab = "X Variable",
     ylab = "Y Variable",
     pch = 19,
     col = "blue")

# Highlight outlier in red
points(8, 30, col = "red", pch = 19, cex = 1.5)

# Fit regression model
model = lm(y ~ x)

# Plot scatter plot
plot(x, y,
     main = "Scatter Plot with Regression Line and Outlier",
     pch = 19)

# Add regression line
abline(model, col = "blue", lwd = 2)
#===================================

# Data with outlier
data = c(45, 48, 50, 52, 49, 51, 47, 46, 100)
hist(data,
     main = "Histogram Showing Outlier",
     xlab = "Values",
     col = "lightblue",
     border = "black")
hist(data,
     probability = TRUE,
     main = "Histogram with Density Curve",
     col = "lightgreen")

lines(density(data), col = "red", lwd = 2)



#----ex
data = c(45,48,50,52,49,51,47,46,100)
hist(data)
lines(density(data), col = "red", lwd = 2)

#-------------------pair plot
# Use built-in dataset
data(iris)

# Pair plot
pairs(iris[,1:4],
      main = "Pair Plot of Iris Dataset",
      pch = 19,
      col = "blue")


#----------------- ex2
# Create dataset
df = data.frame(
  X1 = c(10,12,14,16,18),
  X2 = c(20,24,28,32,36),
  X3 = c(5,7,9,11,50)  # 50 is outlier
)

# Pair plot
pairs(df,
      main = "Multivariate Scatter Plot",
      pch = 19,
      col = "darkgreen")
#--------------------
pairs(iris[,1:4],
      col = iris$Species,
      pch = 19)

#-------------- ggplot
install.packages("GGally")
#library(GGally)
#ggpairs(iris)
#library(ggplot2)
#library(GGally)
pairs(iris[,1:4],
      main = "Pair Plot",
      pch = 19,
      col = "blue")

ggpairs(iris)


#============================ REINSTALL ALL
remove.packages(c("rlang","vctrs","ggplot2","GGally"))

install.packages(c("rlang","vctrs","ggplot2","GGally"))

library(GGally)
ggpairs(iris)

#------------------ ANALYTICAL METHOD--------------
#1.	Z-Score (Standard Score Method)

# Sample data
x = c(10, 12, 14, 15, 18, 100)

# Calculate Z-score
z = (x - mean(x)) / sd(x)
z

# Detect outliers
outliers = x[abs(z) > 2]
outliers

abs(z)
#--------------IQR--------
# Sample data
x = c(10, 12, 14, 15, 18, 22, 90)

# Calculate quartiles
Q1 = quantile(x, 0.25);Q1
Q3 = quantile(x, 0.75);Q3

# Calculate IQR
IQR_value = IQR(x)
IQR_value
#---(or)
IQR_value1 = Q3-Q1

# Limits
lower = Q1 - 1.5 * IQR_value
upper = Q3 + 1.5 * IQR_value
lower
upper

tr = x[];tr
tr1 = x();tr1

# Find outliers
outliers = x[x < lower | x > upper]
outliers

#-------------Mahalanobis Distance---
# Create dataset
data = data.frame(
  X1 = c(10,12,14,16,18,50),
  X2 = c(20,25,27,31,38,98)
)
data
# Show distances
md = mahalanobis(data,
                  colMeans(data),
                  cov(data))
md
# Chi-square critical value
cutoff = qchisq(0.95, df=2)
cutoff
# Detect outliers
outliers = md > cutoff
outliers



#----------------Isolation Forest method-----------
library(isotree)

data4 = data.frame(
  X = c(10,12,14,16,18,50),
  Y = c(20,25,27,31,38,98)
)
data4
model = isolation.forest(data4)

scores = predict(model, data4)

print(scores)

# Mark outliers
outliers = scores > 0.6

print(outliers)

# Plot
plot(data4$X, data4$Y,
     pch=19,
     col=ifelse(outliers,"red","blue"),
     main="Isolation Forest Outlier Detection")



#------------------ DBSCAN
library(dbscan)

data6 = data.frame(X=c(2,3,4,5,6,20),
                   Y=c(3,4,5,6,7,25))
data6

model = dbscan(data6, eps=2, minPts=2)

model$cluster
