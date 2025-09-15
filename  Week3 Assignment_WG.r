# Week3 Assignment 

## PRELIMINARY EXPLORATION OF THE IRIS DATASET

# Load the iris dataset
data(iris)
# Display the structure of the dataset
str(iris)
# Display the first few rows of the dataset
head(iris)
# Summary statistics of the dataset
summary(iris)
# Check for missing values
sum(is.na(iris)) 
# dimensions of the dataset
dim(iris)
# Number of rows
nrow(iris)
# Number of columns
ncol(iris)
# Column names
colnames(iris)
# Data types of each column
sapply(iris, class)
# Unique species in the dataset
unique(iris$Species)
# Count of each species
table(iris$Species)
# Mean of Sepal.Length
mean(iris$Sepal.Length)
# Median of Sepal.Length
median(iris$Sepal.Length)
# Standard deviation of Sepal.Length
sd(iris$Sepal.Length)
# Variance of Sepal.Length
var(iris$Sepal.Length)
# Range of Sepal.Length
range(iris$Sepal.Length)
# Interquartile range of Sepal.Length
IQR(iris$Sepal.Length)
# Correlation between Sepal.Length and Sepal.Width

   






#1a) Histogram of Sepal.Width
data(iris)              
hist(iris$Sepal.Width, 
     main="Histogram of Sepal Width", 
     xlab="Sepal Width (cm)", 
     col="lightblue", 
     border="black")



#1c) Actual values of Sepal.Width Mean and Median
mean_sepal_width <- mean(iris$Sepal.Width)
median_sepal_width <- median(iris$Sepal.Width)
mean_sepal_width
median_sepal_width





# 1d Quartile value corresponding to 27% of Sepal.Width
quantile_73 <- quantile(iris$Sepal.Width, 0.73)
quantile_73


# alt 
quantile(iris$Sepal.Width, probs = 0.73)


# 1e) Scatterplots of each pair of variables in the iris dataset
pairs(iris[, 1:4], 
      main="Scatterplot Matrix of Iris Dataset", 
      pch=19, 
      col=iris$Species)     



# 1f)alt Scatterplot of pairs of iris dataset


# alt Scatterplot of pairs of iris dataset
pairs(iris[, 1:4], 
      main="Scatterplot Matrix of Iris Dataset", 
      pch=19, 
      col=iris$Species) 


#


#1f) Strongest correlation
cor_matrix <- cor(iris[, 1:4])
cor_matrix
# The strongest correlation is between Petal.Length and Petal.Width
# with a correlation coefficient of approximately 0.96.















## PRELIMINARY EXPLORATION OF THE PLANTGROWTH DATASET

# Load the PlantGrowth dataset
data(PlantGrowth)
# Display the structure of the dataset
str(PlantGrowth)
# Display the first few rows of the dataset
head(PlantGrowth)
# Summary statistics of the dataset
summary(PlantGrowth)
# Check for missing values
sum(is.na(PlantGrowth)) # Should return 0 if there are no missing values
# Check the levels of the 'group' factor
levels(PlantGrowth$group)
# Check the number of observations in each group
table(PlantGrowth$group)
# Visualize the data using a boxplot
boxplot(weight ~ group, data = PlantGrowth, main = "Boxplot of Plant We
ight by Group", xlab = "Group", ylab = "Weight")
# Visualize the data using a histogram
hist(PlantGrowth$weight, main = "Histogram of Plant Weights", xlab = "Weight", breaks = 10)
# Visualize the data using a scatter plot
plot(PlantGrowth$weight ~ as.numeric(PlantGrowth$group), main = "Scatter
plot of Plant Weight by Group", xlab = "Group (numeric)", ylab = "Weight")
# Check for outliers using boxplot statistics
boxplot.stats(PlantGrowth$weight)$out
# Calculate the mean and standard deviation of weights for each group
aggregate(weight ~ group, data = PlantGrowth, FUN = function(x) c(mean = mean
, sd = sd(x)))
# Check the distribution of weights using a Q-Q plot
qqnorm(PlantGrowth$weight)
qqline(PlantGrowth$weight, col = "red")
# Check for normality using the Shapiro-Wilk test
shapiro.test(PlantGrowth$weight)






#2a)  Histogram of weights
#define the breakipoints for the histogram
breaks <- seq(3.3, max(PlantGrowth$weight) + 0.3, by = 0.3)

#Histogram of weights with specified breaks
hist(PlantGrowth$weight, main = "Histogram of Plant.Growth Weights", xlab = "Weight", breaks = breaks, col = "lightblue", border = "black")




#2b) Boxplot of weights separated by group
boxplot(weight ~ group, data = PlantGrowth, main = "Boxplot of Weights seperated by Group", xlab = "Group", ylab = "Weight", col = c("lightgreen", "lightcoral", "lightblue"))          



#2c) First quartile below the minimium of trt2 weights
# Calculate the first quartile (Q1) of weights in group "trt2"
Q1_trt2 <- quantile(PlantGrowth$weight[PlantGrowth$group == "trt2"], 0.25)    
# Calculate the minimum weight in group "trt2"
min_trt2 <- min(PlantGrowth$weight[PlantGrowth$group == "trt2"])    
# Check if Q1 is below the minimum weight
Q1_below_min <- Q1_trt2 < min_trt2    
Q1_trt2
min_trt2
Q1_below_min   # This should return FALSE, indicating that Q1 is not below the minimum weight





#2c) Percentage below the minimum of trt2 weights
# Calculate the minimum weight in group "trt2"
min_trt2 <- min(PlantGrowth$weight[PlantGrowth$group == "trt2"])    
# Calculate the percentage of weights in group "trt1" that are below the minimum weight of group "trt2"
percentage_below_min <- mean(PlantGrowth$weight[PlantGrowth$group == "trt1"] < min_trt2) * 100    
percentage_below_min   # This will give the percentage of weights in "trt1" that are below the minimum weight of "trt2" (should be 0% if none are below)                      
min_trt2



#2d) Exact percentage of weights in trt1 that are below the minimum weight of trt2
# Calculate the minimum weight in group "trt2"
min_trt2 <- min(PlantGrowth$weight[PlantGrowth$group == "trt2"])    
# Calculate the exact percentage of weights in group "trt1" that are
trt1_weights <- PlantGrowth$weight[PlantGrowth$group == "trt1"]    
# Count how many weights in "trt1" are below the minimum weight of "trt2"
count_below_min <- sum(trt1_weights < min_trt2)    
# Calculate the total number of weights in "trt1"
total_trt1 <- length(trt1_weights)    
# Calculate the exact percentage
exact_percentage_below_min <- (count_below_min / total_trt1) * 100    
exact_percentage_below_min   # This will give the exact percentage of weights in "trt1" that are below the minimum weight of "trt2" (should be 0% if none are below)                      
min_trt2
count_below_min
total_trt1                    





#2e) Barplot of the variable Group with weight above 5.5          
# Create a subset of the data with weights above 5.5
subset_above_5.5 <- subset(PlantGrowth, weight > 5.5)    
#using heat.colors()
colors <- heat.colors(length(unique(subset_above_5.5$group)))
barplot(table(subset_above_5.5$group), main = "Barplot of Groups with Weights Above 5.5", xlab = "Group", ylab = "Count", col = colors)   
table(subset_above_5.5$group)   # Display the counts for each group with weights above 5.5                        
table(PlantGrowth$group)   # Display the counts for each group in the original dataset                            

