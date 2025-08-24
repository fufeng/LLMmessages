# Set the working directory to the desktop
#setwd("/Users/LucindaGullison/Desktop")
library(ggplot2)
if (!requireNamespace("dplyr", quietly = TRUE)) {
  install.packages("dplyr")
}
library(dplyr)

library(tidyr)



# Set the path to your Excel file
file_path <- "/Users/fengfu/Dartmouth College Dropbox/Feng Fu/ChatGPT Message Research/ChatGPT MTurk_SusRemResults2.csv"

# Read data from Excel file

my_data <- read.csv(file_path, na.strings = c("", "NA", "N/A"))
nrow(my_data)
my_data[100, ]


# Display the first few rows of the data
head(my_data)




#DEMOGRAPHIC BAR GRAPHS


# Install and load ggplot2 package
#install.packages("ggplot2")
library(ggplot2)




# Assuming your data frame is named my_data
# Convert the "Age" column to a factor to maintain order in the plot
my_data_filtered_Age <- my_data %>% filter(!is.na(Age))

# Create a bar plot for age
ggplot(my_data_filtered_Age, aes(x = Age)) +
  geom_bar(fill = "blue", alpha = 0.7) +
  labs(title = "Distribution of Age",
       x = "Age Group",
       y = "Count") +
  theme_minimal()


# Assuming your data frame is named my_data

# Create a bar plot for the "Race" variable
my_data_filtered_Race <- my_data %>% filter(!is.na(Race))
print(my_data_filtered_Race)

ggplot(my_data_filtered_Race, aes(x = Race, fill = Race)) +
  geom_bar() +
  labs(title = "Distribution of Race",
       x = "Race",
       y = "Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# Create a bar plot for the "Gender" variable
# Remove rows with N/A values in the Gender column
my_data_filtered_Gender <- my_data %>% filter(!is.na(Gender))


# Create the bar graph
ggplot(my_data_filtered_Gender, aes(x = Gender, fill = Gender)) +
  geom_bar() +
  labs(title = "Distribution of Gender",
       x = "Gender",
       y = "Count") +
  theme_minimal()








# Create a bar plot for the "Education" variable

#remove N/a
my_data_filtered_Education <- my_data %>% filter(!is.na(Education))


ggplot(my_data_filtered_Education, aes(x = Education, fill = Education)) +
  geom_bar() +
  labs(title = "Distribution of Education",
       x = "Education Level",
       y = "Count") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


#CHANGE THE DATA SO THAT CHATGPT = 1, ORIGINAL = -1

# Load the dplyr package
library(dplyr)

# Recode the Q1AB variable
my_data <- my_data %>%
  mutate(Q1AB = ifelse(Q1AB == "Message A", -1, ifelse(Q1AB == "Message B", 1, NA)))

# Recode the Q2AB variable
my_data <- my_data %>%
  mutate(Q2AB = ifelse(Q2AB == "Message A", 1, ifelse(Q2AB == "Message B", -1, NA)))

# Recode the Q3AB variable
my_data <- my_data %>%
  mutate(Q3AB = ifelse(Q3AB == "Message A", -1, ifelse(Q3AB == "Message B", 1, NA)))

# Recode the Q4AB variable
my_data <- my_data %>%
  mutate(Q4AB = ifelse(Q4AB == "Message A", 1, ifelse(Q4AB == "Message B", -1, NA)))



# Recode the Q5AB variable
my_data <- my_data %>%
  mutate(Q5AB = ifelse(Q5AB == "Message A", 1, ifelse(Q5AB == "Message B", -1, NA)))


# Recode the Q6AB variable
my_data <- my_data %>%
  mutate(Q6AB = ifelse(Q6AB == "Message A", 1, ifelse(Q6AB == "Message B", -1, NA)))

# Display the modified data frame
head(my_data)




#CREATE NEW VARIABLES, Q1W, Q2W, Q3W, Q4W, Q5W, Q7W

# Create a new variable Q1W as the product of Q1AB and Q1E_1
my_data <- my_data %>%
  mutate(Q1W = Q1AB * Q1E_1)


ggplot(my_data, aes(x = Q1W)) +
  geom_histogram(binwidth = 1, fill = "blue", color = "black", alpha = 0.7) +
  labs(title = "Frequency Plot of Mean ChatGPT Score For Message 1",
       x = "Mean ChatGPT Score",
       y = "Frequency") +
  theme_minimal()


# Create a new variable Q2W as the product of Q2AB and Q2E_1
my_data <- my_data %>%
  mutate(Q2W = Q2AB * Q2E_1)

ggplot(my_data, aes(x = Q2W)) +
  geom_histogram(binwidth = 1, fill = "blue", color = "black", alpha = 0.7) +
  labs(title = "Frequency Plot of Q2W",
       x = "Q2W",
       y = "Frequency") +
  theme_minimal()


# Create a new variable Q3W as the product of Q3AB and Q3E_1
my_data <- my_data %>%
  mutate(Q3W = Q3AB * Q3E_1)

ggplot(my_data, aes(x = Q3W)) +
  geom_histogram(binwidth = 1, fill = "blue", color = "black", alpha = 0.7) +
  labs(title = "Frequency Plot of Q3W",
       x = "Q3W",
       y = "Frequency") +
  theme_minimal()

# Create a new variable Q4W as the product of Q4AB and Q4E_1
my_data <- my_data %>%
  mutate(Q4W = Q4AB * Q4E_1)

ggplot(my_data, aes(x = Q4W)) +
  geom_histogram(binwidth = 1, fill = "blue", color = "black", alpha = 0.7) +
  labs(title = "Frequency Plot of Q4W",
       x = "Q4W",
       y = "Frequency") +
  theme_minimal()


# Create a new variable Q5W as the product of Q5AB and Q5E_1
my_data <- my_data %>%
  mutate(Q5W = Q5AB * Q5E_1)



# Create a new variable Q6W as the product of Q6AB and Q6E_1
my_data <- my_data %>%
  mutate(Q6W = Q6AB * Q6E_1)



ggplot(my_data, aes(x = Q6W)) +
  geom_histogram(binwidth = 1, fill = "blue", color = "black", alpha = 0.7) +
  labs(title = "Frequency Plot of Q6W",
       x = "Q6W",
       y = "Frequency") +
  theme_minimal()


# Display the modified data frame
head(my_data)

#FIND ROW MEANS
# Assuming your data frame is named my_data

# Calculate the row means for Q1W, Q2W, Q3W, Q4W, Q5W, and Q6W
my_data$QW <- rowMeans(my_data[, c("Q1W", "Q2W", "Q3W", "Q4W", "Q5W", "Q6W")], na.rm = TRUE)

# Display the modified data frame
head(my_data)

# Calculate the mean of the QW column
mean_QW <- mean(my_data$QW, na.rm = TRUE)

# Display the mean value
print(mean_QW)

boxplot(my_data$QW,
        main = "Boxplot of mean_QW",
        xlab = "mean_QW",
        ylab = "Values")

#t test on QW
# First, let's extract the QW variable
QW <- my_data$QW

# Define the specific value you're testing against
specific_value <- 0

# Perform the one-sample t-test
t_test_result <- t.test(QW, mu = specific_value)

# Print the results
print(t_test_result)

#PLOT ROWMEANS

# Create a histogram for the QW column
ggplot(my_data, aes(x = QW)) +
  geom_histogram(binwidth = 1, fill = "blue", color = "black", alpha = 0.7) +
  labs(title = "Frequency Plot of QW",
       x = "QW",
       y = "Frequency") +
  theme_minimal() 

#create boxplot of QW

ggplot(my_data, aes(x = 1, y = QW)) +
  geom_boxplot() +
  labs(title = "Boxplot of QW",
       x = "",  # No need for x-axis label in this case
       y = "QW Values") +
  theme_minimal()


summary(my_data$QW)


#boxplot with six questions

# Assuming your dataset is named my_data
# Replace 'Q1W', 'Q2W', ..., with the actual variable names in your dataset

# Calculate means for each variable
#means_data <- my_data %>%
 # summarise(across(c(Q1W, Q2W, Q3W, Q4W, Q5W, Q6W), mean, na.rm = TRUE))
# Install and load dplyr package if not already installed
if (!requireNamespace("dplyr", quietly = TRUE)) {
  install.packages("dplyr")
}
library(dplyr)

# Calculate the means of specified columns, removing NA values
means_data <- my_data %>%
  summarise(across(c(Q1W, Q2W, Q3W, Q4W, Q5W, Q6W), mean, na.rm = TRUE))


print(means_data)
# Reshape the data for plotting
# Extracting the relevant columns for ANOVA
QW_data <- my_data[, c("Q1W", "Q2W", "Q3W", "Q4W", "Q5W", "Q6W")]

# Assuming your data is stored in a dataframe named 'my_data'
# Extracting the relevant columns for ANOVA
QW_data <- my_data[, c("Q1W", "Q2W", "Q3W", "Q4W", "Q5W", "Q6W")]

# Reshaping the data into long format

#library(reshape2)


#QW_data_long <- melt(QW_data)


# Install and load reshape2 package if not already installed
if (!requireNamespace("reshape2", quietly = TRUE)) {
  install.packages("reshape2")
}
library(reshape2)

# Transform the data frame from wide to long format
QW_data_long <- melt(QW_data)

# Performing ANOVA
anova_result <- aov(value ~ variable, data = QW_data_long)

# Printing the ANOVA result
print(summary(anova_result))


# Create a bar graph
ggplot(means_data_long, aes(x = Variable, y = Mean, fill = Variable)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Message-Specific ChatGPT Scores",
       x = "Message",
       y = "Mean ChatGPT Score") +
  theme_minimal()


#anova test




means_data_long <-melt(means_data)

# Create a bar graph with customized x-axis labels
ggplot(means_data_long, aes(x = Variable, y = Mean, fill = Variable)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Message-Specific ChatGPT Scores",
       x = "Message",
       y = "Mean ChatGPT Score") +
  scale_x_discrete(labels = c("M1", "M2", "M3", "M4", "M5", "M6")) +  # Specify new labels here
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))



#Compared QW with Q7
ggplot(my_data, aes(x = CS._1, y = QW)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +  # Add a linear regression line
  labs(title = "ChatGPT Views vs. Message Ratings",
       x = "ChatGPT Views",
       y = "Message Ratings") +
  theme_minimal()


head(my_data)
mean(my_data$CS._1, na.rm = TRUE)

# Assuming 'my_data' is your data frame
# Check the structure of the variable
str(my_data$CS._1)

# Create a frequency table
freq_table <- table(my_data$CS._1)

# Plot the bar graph
barplot(freq_table, 
        main = "ChatGPT View Frequency Distribution", 
        xlab = "ChatGPT Views", 
        ylab = "Frequency", 
        col = "skyblue",
        cex.lab = 1,   
        cex.axis = 1,
        font.main = 1)

#counting number positive vs negative vs 0
positive_responses <- sum(my_data$CS._1 > 0)
print(positive_responses)

negative_responses <- sum(my_data$CS._1 < 0)
print(negative_responses)

zero_responses <- sum(my_data$CS._1 == 0)
print(zero_responses)

#t test for chatgpt views
# Extracting the variable for the t-test
CS_1 <- my_data$CS._1

# Performing the t-test
t_test_result <- t.test(CS_1)

# Printing the t-test result
print(t_test_result)


#views on chatgpt vs ratings
str(my_data$QW)
str(my_data$CS._1)

# Perform correlation test
correlation_test <- cor.test(my_data$QW, my_data$CS._1)

# Extract correlation coefficient and p-value
correlation_coefficient <- correlation_test$estimate
p_value <- correlation_test$p.value

# Print the results
cat("Correlation coefficient:", correlation_coefficient, "\n")
cat("P-value:", p_value, "\n")


#EDUCATION VS QW
# Assuming 'my_data' is your data frame
# Check the structure of the variables
str(my_data$Education)
str(my_data$QW)

# Perform ANOVA
anova_result <- aov(QW ~ Education, data = my_data)

# Summarize the ANOVA results
summary(anova_result)


# Perform ANOVA
anova_result <- aov(CS._1 ~ Education, data = my_data)

# Summarize the ANOVA results
summary(anova_result)

#RACE VS QW AND CS

# Perform ANOVA
anova_result <- aov(CS._1 ~ Race, data = my_data)

# Summarize the ANOVA results
summary(anova_result)

# Perform ANOVA
anova_result <- aov(QW ~ Race, data = my_data)

# Summarize the ANOVA results
summary(anova_result)

# Assuming 'my_data' is your data frame
mean_by_race <- tapply(my_data$QW, my_data$Race, mean)
print(mean_by_race)
race_counts <- table(my_data$Race)
print(race_counts)


#Check for gender
# Assuming 'my_data' is your data frame
# Assuming 'Gender' is a binary variable with levels 'Male' and 'Female'
t_test_result <- t.test(QW ~ Gender, data = my_data)

# Print the result
print(t_test_result)

t_test_result <- t.test(CS._1 ~ Gender, data = my_data)

# Print the result
print(t_test_result)


#FOR AGE
# Perform ANOVA
anova_result <- aov(CS._1 ~ Age, data = my_data)

# Summarize the ANOVA results
summary(anova_result)

#PREVNAR
summary(my_data$Q5W)
head(my_data)

#BINARY STATS


# Recode the Q1AB variable
my_data <- my_data %>%
  mutate(Q1AB = ifelse(Q1AB == "Message A", 0, ifelse(Q1AB == "Message B", 1, NA)))

# Recode the Q2AB variable
my_data <- my_data %>%
  mutate(Q2AB = ifelse(Q2AB == "Message A", 1, ifelse(Q2AB == "Message B", 0, NA)))

# Recode the Q3AB variable
my_data <- my_data %>%
  mutate(Q3AB = ifelse(Q3AB == "Message A", 0, ifelse(Q3AB == "Message B", 1, NA)))


# Recode the Q4AB variable
my_data <- my_data %>%
  mutate(Q4AB = ifelse(Q4AB == "Message A", 1, ifelse(Q4AB == "Message B", 0, NA)))


# Recode the Q5AB variable
my_data <- my_data %>%
  mutate(Q5AB = ifelse(Q5AB == "Message A", 1, ifelse(Q5AB == "Message B", 0, NA)))

head(my_data)
# Recode the Q6AB variable

my_data <- my_data %>%
  mutate(Q6AB = ifelse(Q6AB == "Message A", 1, ifelse(Q6AB == "Message B", 0)))
means_dataAB <- my_data %>%
  summarise(across(c(Q1AB, Q2AB, Q3AB, Q4AB, Q5AB, Q6AB), mean, na.rm = TRUE))

print(means_dataAB)

head(my_data)

setwd("/Users/LucindaGullison/Desktop")
file_path2 <- "/Users/lucindagullison/Desktop/research/statsr.csv"

data <- read.csv("/Users/lucindagullison/Desktop/research/statsr.csv")
head(data)
install.packages("ppcor")
library(ppcor)

result <- pcor(data, method = "pearson")
# Print the result
print(result)

print(data)
mean()

#graph of message length vs chatgpt score
plot(data$mlength, data$score, col = "blue", pch = 16, main = "Scatterplot of mlength vs. score", xlab = "mlength", ylab = "score")


# Your data
mlength <- c(57, 19, 17, 36, 70, 24)
score <- c(-1.198529, 0.2426471, -1.220588, 1.514706, 0.9338235, 0.4632353)

# Create a data frame with your variables
data <- data.frame(mlength, score)

# Create a scatterplot
plot(data$mlength, data$score, col = "blue", pch = 16, 
     main = "Message Length vs. ChatGPT Score", 
     xlab = "Message Length in Words", ylab = "Mean ChatGPT Score")



# Add a regression line
abline(lm(score ~ mlength, data = data), col = "green")

#REGRESSION TESTING MLENGTH VS SCORE
model <- lm(score ~ mlength, data = data)

# Get summary of the regression model
summary(model)


#SUBSET DATA

# Your data
mlength <- c(57, 19, 17, 36, 70, 24)
score <- c(-1.198529, 0.2426471, -1.220588, 1.514706, 0.9338235, 0.4632353)

# Create a data frame with your variables
data <- data.frame(mlength, score)

# Create a scatterplot

plot(data$mlength, data$score, col = "blue", pch = 16, 
     main = "Message Length vs. ChatGPT Score", 
     xlab = "Message Length in Words", ylab = "Mean ChatGPT Score")



# Add a regression line
abline(lm(score ~ mlength, data = data), col = "green")



#SUBSET DATA
# Your data
mlength <- c(57, 19, 17, 36, 70, 24)
score <- c(-1.198529, 0.2426471, -1.220588, 1.514706, 0.9338235, 0.4632353)

# Create a data frame with your variables
data <- data.frame(mlength, score)

# Subset the data to include only the 2nd, 4th, 5th, and 6th entries
subset_data <- data[c(2, 4, 5, 6), ]

# Create a scatterplot with subset_data
plot(subset_data$mlength, subset_data$score, col = "blue", pch = 16, 
     main = "Message Length vs. ChatGPT Score (Subset)", 
     xlab = "Message Length in Words", ylab = "Mean ChatGPT Score")

# Add a regression line
abline(lm(score ~ mlength, data = subset_data), col = "green")




# Subset the dataframe to include only the 2nd, 4th, 5th, and 6th entries
subset_data <- data[c(2, 4, 5, 6), ]

# Fit the regression model on the subset
model_subset <- lm(score ~ mlength, data = subset_data)

# Get summary of the regression model for the subset
summary(model_subset)



y_range <- c(min(-3), max(3))  

# Plot with adjusted y-axis range
plot(data$mlength, data$score, col = "blue", pch = 16, 
     main = "Message Length vs. ChatGPT Score", 
     xlab = "Message Length in Words", ylab = "Mean ChatGPT Score",
     ylim = y_range, 
     font.main = 1)

# Add a regression line
abline(lm(score ~ mlength, data = data), col = "green")


#chatgpt vs AB
# Assuming data is your data frame
boxplot(score ~ CGPT1A, data = data, 
        col = c("blue", "green"),
        xlab = "ChatGPT Message Placement",
        ylab = "Mean ChatGPT Score",
        main = "ChatGPT Score vs. ChatGPT Message Placement")

#VERSION 2

# Assuming data$CGPT1A is a factor variable
data$CGPT1A <- factor(data$CGPT1A, levels = c("1", "0"))  # Switched order

# Assuming data$CGPT1A is a factor variable
data$CGPT1A <- factor(data$CGPT1A, levels = c("1", "0"))  # Switched order

par(font.main = 1)  # Set font weight to normal (unbold)

# Create an empty boxplot to set up the plot
bp <- boxplot(score ~ CGPT1A, data = data, 
              col = c("green", "blue"),  # Adjust colors if needed
              xlab = "ChatGPT Message Placement",
              ylab = "Mean ChatGPT Score",
              main = "ChatGPT Score vs. ChatGPT Message Placement",
              xaxt = "n")

# Define custom x-axis labels
axis(side = 1, at = 1:2, labels = c("First (Message A)", "Second (Message B)"))  # Adjust labels


#t test 
# Subset the data into two groups based on CGPT1A
group0 <- subset(data, CGPT1A == 0)$score
group1 <- subset(data, CGPT1A == 1)$score

# Perform the t-test
t_test_result <- t.test(group0, group1)

# Print the result
print(t_test_result)


