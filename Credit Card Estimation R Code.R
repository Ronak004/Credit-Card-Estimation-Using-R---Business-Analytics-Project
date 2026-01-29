#Import relevant packages
library(data.table)
library(rpart)
library(rpart.plot)
library(caTools)
library(nnet)
library(glm2)
library(car)
library(ggplot2)
library(dplyr)

setwd("C:/Users/Eric Lim/Documents/NTU Stuff/Year 2/Sem 1/BC2406 Analytics 1/Final Project/Submission")

data1 <- fread("Credit_card.csv")
data2 <- fread("Credit_card_label.csv")

str(data1)
str(data2)

merged_data <- merge(data1,data2,by = "Ind_ID")
str(merged_data)

#Check for NA and duplicates

sum(duplicated(merged_data)) #No duplicate

sum(is.na(merged_data)) #NA in data
merged_data[,merged_data == ""] #Some values are ""


cleaned_data <- merged_data
cleaned_data[cleaned_data == ""] <- NA


sum(is.na(cleaned_data))

colnames(cleaned_data)

sum(is.na(cleaned_data$Ind_ID))
sum(is.na(cleaned_data$GENDER)) #7 NA
sum(is.na(cleaned_data$Car_Owner))
sum(is.na(cleaned_data$Propert_Owner))
sum(is.na(cleaned_data$CHILDREN))
sum(is.na(cleaned_data$Annual_income)) #23 NA
sum(is.na(cleaned_data$Type_Income))
sum(is.na(cleaned_data$EDUCATION))
sum(is.na(cleaned_data$Marital_status))
sum(is.na(cleaned_data$Housing_type))
sum(is.na(cleaned_data$Birthday_count)) #22 NA
sum(is.na(cleaned_data$Employed_days)) 
sum(is.na(cleaned_data$Mobile_phone))
sum(is.na(cleaned_data$Work_Phone))
sum(is.na(cleaned_data$Phone))
sum(is.na(cleaned_data$EMAIL_ID))
sum(is.na(cleaned_data$Type_Occupation)) #488 NA
sum(is.na(cleaned_data$Family_Members))
sum(is.na(cleaned_data$label))

#Total of 7 NA from GENDER, 23 from Annual_income, 22 from Birthday_count, 488 from Type_Occupation, total 540
#Large number of NA for Type_Occupation

cleaned_data[is.na(Type_Occupation)] #Pensioner should not be removed, Type_Occupation should be Under Pension
cleaned_data[, Type_Occupation_Cleaned := Type_Income=="Pensioner",]
cleaned_data$Type_Occupation_Cleaned <- ifelse(cleaned_data$Type_Occupation_Cleaned == T, "Under Pension", cleaned_data$Type_Occupation)

cleaned_data

cleaned_data[is.na(Type_Occupation_Cleaned)] 

sum(is.na(cleaned_data[is.na(Type_Occupation_Cleaned)][,c("GENDER","Annual_income",'Birthday_count')])) #7 NA among 224 rows where Type_Occupation_Cleaned is NA
sum(is.na(cleaned_data[is.na(Type_Occupation_Cleaned)][,GENDER]))
sum(is.na(cleaned_data[is.na(Type_Occupation_Cleaned)][,Annual_income])) #4 NA
sum(is.na(cleaned_data[is.na(Type_Occupation_Cleaned)][,Birthday_count])) #3 NA

cleaned_data[is.na(Type_Occupation_Cleaned) & is.na(Birthday_count)] #To remove
cleaned_data[is.na(Type_Occupation_Cleaned) & is.na(Annual_income)] #To remove

str(cleaned_data)

final_data <- cleaned_data[!(is.na(Type_Occupation_Cleaned) & is.na(Birthday_count))]
final_data <- final_data[!(is.na(Type_Occupation_Cleaned) & is.na(Annual_income))]
final_data <- final_data[, Type_Occupation := NULL]

str(final_data) #1,548 rows

final_data[is.na(Type_Occupation_Cleaned) & is.na(Birthday_count)] #Check for successful removal
final_data[is.na(Type_Occupation_Cleaned) & is.na(Annual_income)] #Check for successful removal

sum(is.na(final_data)) #262 NA

sum(is.na(final_data$Type_Occupation_Cleaned)) #217 NA
sum(is.na(final_data$GENDER)) #7 NA
sum(is.na(final_data$Annual_income)) #19 NA
sum(is.na(final_data$Birthday_count)) #19 NA

sum(is.na(final_data[is.na(final_data$GENDER)]))
sum(is.na(final_data[is.na(final_data$Annual_income)]))
sum(is.na(final_data[is.na(final_data$Birthday_count)]))
sum(is.na(final_data[is.na(final_data$Type_Occupation_Cleaned)]))
#All rows with NA contain only 1 NA each

str(final_data)

#Delete rows with NA in GENDER, Annual_income, Birthday_count 
final_data <- final_data[!is.na(GENDER)]
final_data <- final_data[!is.na(Annual_income)]
final_data <- final_data[!is.na(Birthday_count)]

#Change NA for Type_Occupation_Cleaned to "Others"
final_data$Type_Occupation_Cleaned <- ifelse(is.na(final_data$Type_Occupation_Cleaned) == T, "Others", final_data$Type_Occupation_Cleaned)
sum(is.na(final_data))
final_data[,.N,Type_Occupation_Cleaned][order(-N)] #217 NAs converted to others

str(merged_data)
str(final_data) #1,496 rows out of original 1,548 rows

#Check class of columns

# Gender: Gender information: To factor
# Car_owner: Having car or not: To boolean
# Propert_owner: Having property or not: To boolean
# Children: Count of children
# Annual_income: Annual income
# Type_Income: Income type: To factor
# Education: Education level: To factor
# Marital_status: Marital_status: To boolean
# Housing_type: Living style: To factor
# Birthday_count: Use backward count from current day (0), -1 means yesterday.
# Employed_days: Start date of employment. Use backward count from current day (0). Positive value means, individual is currently unemployed.
# Mobile_phone: Any mobile phone: To boolean
# Work_phone: Any work phone: To boolean
# Phone: Any phone number: To boolean
# EMAIL_ID: Any email ID: To boolean
# Type_Occupation: Occupation To factor
# Family_Members: Family size
# Label: 0 is application approved and 1 is application rejected.: To boolean

final_data$GENDER <- as.factor(final_data$GENDER)
levels(final_data$GENDER)

final_data$Type_Income <- as.factor(final_data$Type_Income)
levels(final_data$Type_Income)

final_data$EDUCATION <- as.factor(final_data$EDUCATION)
levels(final_data$EDUCATION)

final_data$Marital_status <- as.factor(final_data$Marital_status)
levels(final_data$Marital_status)

final_data$Housing_type <- as.factor(final_data$Housing_type)
levels(final_data$Housing_type)

final_data$Type_Occupation_Cleaned <- as.factor(final_data$Type_Occupation_Cleaned)
levels(final_data$Type_Occupation_Cleaned)

final_data$Car_Owner <- ifelse(final_data$Car_Owner == 'Y', T, F)
final_data$Propert_Owner <- ifelse(final_data$Propert_Owner == 'Y', T, F)
final_data$Mobile_phone <- ifelse(final_data$Mobile_phone == 1, T, F)
final_data$Work_Phone <- ifelse(final_data$Work_Phone == 1, T, F)
final_data$Phone <- ifelse(final_data$Phone == 1, T, F)
final_data$EMAIL_ID <- ifelse(final_data$EMAIL_ID == 1, T, F)
final_data$label <- ifelse(final_data$label == 0, T, F)

#Convert Birthday_count and Employed_days into year
final_data[,Age:= abs(round(ceiling(Birthday_count)/365))] 
final_data[,Years_Employed:= round(ceiling(ifelse(Employed_days>0,0,abs(Employed_days)/365)))] 

#Remove Birthday_count and Employed_days
final_data[, Birthday_count:= NULL]
final_data[, Employed_days:= NULL]

str(final_data)

final_data[,.N,Mobile_phone] #All True, to be removed

final_data[, Mobile_phone:= NULL]

str(final_data) #Final cleaned data for analysis

write.csv(final_data, "C:/Users/Eric Lim/Documents/NTU Stuff/Year 2/Sem 1/BC2406 Analytics 1/Final Project/Submission/cleaned_data.csv", row.names=FALSE) #Save as csv for XGBoost in Python

#Plotting graphs for data exploration#

#Figure 1: Density plot for annual income
ggplot(final_data, aes(x = Annual_income, fill = as.factor(label))) + 
  geom_density(alpha = 0.5) + 
  ggtitle("Density Plot of Annual Income by Approval Status") +
  labs(fill = "Approval Status") +
  scale_fill_manual(values = c("blue", "red"))


colors()

ggplot(final_data, aes(x = Annual_income, fill = as.factor(label))) + 
  geom_density(alpha = 0.6, color = "black") +
  ggtitle("Density Plot of Annual Income by Approval Status") +
  labs(x = "Annual Income", y = "Density", fill = "Approval Status") +
  scale_fill_manual(values = c("tomato", "cornflowerblue")) + 
  theme_minimal() + 
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"), 
    axis.title = element_text(size = 14),  
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10) 
  )

colors()

#Figure 2:Density plot for Years_Employed
ggplot(final_data, aes(x = Years_Employed, fill = as.factor(label))) + 
  geom_density(alpha = 0.6, color = "black") +
  ggtitle("Density Plot of Years Employed by Approval Status") +
  labs(x = "Years Employed", y = "Density", fill = "Approval Status") +
  scale_fill_manual(values = c("tomato", "cornflowerblue")) + 
  theme_minimal() + 
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"), 
    axis.title = element_text(size = 14),  
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10) 
  )

#Figure 3: Proportion of Credit Card Application Approvals
# Summary of count by approval status
summary_data <- final_data %>%
  count(label) %>%
  mutate(approval_status = ifelse(label, "Approved", "Not Approved"))

# Plotting the refined pie chart
ggplot(summary_data, aes(x = "", y = n, fill = approval_status)) +
  geom_bar(stat = "identity", width = 1, color = "white") + 
  labs(title = "Proportion of Credit Card Application Approvals",
       fill = "Approval Status") +
  coord_polar("y") +  
  scale_fill_manual(values = c("skyblue", "salmon")) +
  theme_minimal() +
  theme(axis.title.x = element_blank(), 
        axis.title.y = element_blank(),  
        axis.text = element_blank(),  
        panel.grid = element_blank(),   
        plot.title = element_text(hjust = 0.5, size = 16)) +
  geom_text(aes(label = paste0(round(n / sum(n) * 100, 1), "%")), 
            position = position_stack(vjust = 0.55), color = "black", size = 5)

#Figure 4: Proportion Plot of Gender
ggplot(final_data, aes(x = EDUCATION, fill = GENDER)) +
  geom_bar(position = "fill") +
  xlab("Education") +
  ylab("Proportion") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"), 
    axis.title = element_text(size = 14),  
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10) 
  )

#Figure 5: Heatmap of Car Owner and Property Owner by Age Group
# Define age groups
final_data$Age_Group <- cut(final_data$Age, 
                            breaks = c(0, 25, 35, 45, 55, 65, Inf), 
                            labels = c("18-25", "26-35", "36-45", "46-55", "56-65", "65+"))

# Ensure all combinations of Car_Owner, Propert_Owner, and Age_Group are represented
combinations <- CJ(Car_Owner = unique(final_data$Car_Owner),
                   Propert_Owner = unique(final_data$Propert_Owner),
                   Age_Group = unique(final_data$Age_Group))

# Calculate the counts, missing combinations filled with 0
count_data <- final_data[, .N, by = .(Car_Owner, Propert_Owner, Age_Group)]
count_data <- merge(combinations, count_data, by = c("Car_Owner", "Propert_Owner", "Age_Group"), all.x = TRUE)
count_data[is.na(N), N := 0] 
colnames(count_data)[4] <- "Frequency"  

# Create the heatmap
ggplot(count_data, aes(x = Car_Owner, y = Propert_Owner, fill = Frequency)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "lightblue", high = "darkblue", name = "Frequency") +
  facet_wrap(~ Age_Group) +
  labs(title = "Heatmap of Car Owner and Property Owner by Age Group",
       x = "Car Owner",
       y = "Property Owner") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"), 
    axis.title = element_text(size = 14),  
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10) 
  )

#Figure 6: Boxplot of Employment Duration by Income Type
ggplot(final_data, aes(x = Type_Income, y = Years_Employed, fill = Type_Income)) +
  geom_boxplot() +
  labs(title = "Employment Duration by Income Type", x = "Income Type", y = "Employment (Years)") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"), 
    axis.title = element_text(size = 14),  
    legend.title = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 10) 
  )

#Figure 7: Summary statistics for Employment Duration by Income Type

final_data %>%
  group_by(Type_Income) %>%
  summarise(
    Min = min(Years_Employed, na.rm = TRUE),
    Q1 = quantile(Years_Employed, 0.25, na.rm = TRUE),
    Median = median(Years_Employed, na.rm = TRUE),
    Q3 = quantile(Years_Employed, 0.75, na.rm = TRUE),
    Max = max(Years_Employed, na.rm = TRUE),
    Mean = mean(Years_Employed, na.rm = TRUE),
    SD = sd(Years_Employed, na.rm = TRUE)
  )



#-----------------------------------------CART------------------------------------------------
# Previous cleaned data code ends here with 'final_data' as the cleaned dataset


# Convert 'label' to factor if it is not already
final_data$label <- as.factor(final_data$label)

library(ROSE)

table(final_data$label)
prop.table(table((final_data$label)))


cart_data <- final_data[,c("label", "Age","Annual_income","Years_Employed","Type_Occupation_Cleaned")]
cart_data$label <- ifelse(as.character(cart_data$label) == TRUE, 1,0)

table(cart_data$label) 
prop.table(table((cart_data$label))) 
#Imbalanced data

#Balancing data
balanced_data <- setDT(ROSE(label ~ ., data = cart_data, seed = 1)$data)

table(balanced_data$label)

sum(balanced_data$Years_Employed<=0) #Contains negative values
sum(balanced_data$Age<=0)
sum(balanced_data$Annual_income<=0) #Contain negative values

#Changing negative values to 0
balanced_data$Years_Employed <- ifelse(balanced_data$Years_Employed <0, 0, balanced_data$Years_Employed)
balanced_data$Annual_income <- ifelse(balanced_data$Annual_income <0, 0, balanced_data$Annual_income)


# Split data into training and testing sets (70% train, 30% test)
set.seed(42)
split <- sample.split(balanced_data$label, SplitRatio = 0.7)
train_data <- subset(balanced_data, split == TRUE)
test_data <- subset(balanced_data, split == FALSE)

table(test_data$label)

# Train CART model on specified predictors: Age, Annual_income, Years_Employed, Type_Occupation_Cleaned
cart_model <- rpart(label ~ Age + Annual_income + Years_Employed + Type_Occupation_Cleaned, 
                    data = train_data, 
                    method = "class", 
                    control = rpart.control(minsplit = 2, cp = 0))

# Print the initial model and plot it
print(cart_model)
plotcp(cart_model)
rpart.plot(cart_model)

# Determine the optimal complexity parameter (cp) to prune the tree
cp_table <- as.data.table(cart_model$cptable)

# Use the 1-SE rule to find the optimal cp
min_cp_index <- which.min(cp_table$xerror + cp_table$xstd)
error_cap <- cp_table[min_cp_index, xerror + xstd]
optimal_cp_index <- min(which(cp_table$xerror < error_cap))
cp.opt <- sqrt(cp_table[optimal_cp_index, CP] * cp_table[optimal_cp_index - 1, CP])

# Prune the model using the optimal cp
optimal_cart <- prune(cart_model, cp = cp.opt)
rpart.plot(optimal_cart)

# Make predictions on the test set using the pruned model
cart_predictions <- predict(optimal_cart, newdata = test_data, type = "class")

# Evaluate model performance with a confusion matrix
confusion_matrix <- table(actual = test_data$label, prediction = cart_predictions)
print("Confusion Matrix:")
print(confusion_matrix)

# Calculate accuracy and precision
accuracy <- sum(diag(confusion_matrix)) / sum(confusion_matrix)
precision <- confusion_matrix[2, 2] / sum(confusion_matrix[, 2])

cat("Accuracy:", round(accuracy, 3), "\n")
cat("Precision:", round(precision, 3), "\n")


#--------------------------------logistic regression-------------------------------
# Use same test-train data as CART for consistency and better comparison

# Train logistic regression model on specified predictors
logistic_model <- glm(label ~ Age + log1p(Annual_income) + log1p(Years_Employed) + Type_Occupation_Cleaned, 
                      data = train_data, 
                      family = binomial)

# Print model summary
summary(logistic_model)

# Make predictions on the test set (probability of rejection)
predicted_probabilities <- predict(logistic_model, newdata = test_data, type = "response")

# Convert probabilities to binary outcome with threshold 0.5
predicted_classes <- ifelse(predicted_probabilities > 0.5, 1, 0)

# Evaluate model performance with confusion matrix
confusion_matrix <- table(actual = test_data$label, predicted = predicted_classes)
print("Confusion Matrix:")
print(confusion_matrix)

# Calculate accuracy
accuracy <- sum(diag(confusion_matrix)) / sum(confusion_matrix)
cat("Accuracy:", round(accuracy, 3), "\n")

# Calculate precision for class 1 (rejected applications)
precision <- confusion_matrix[2, 2] / sum(confusion_matrix[, 2])
cat("Precision:", round(precision, 3), "\n")

# Calculate average accuracy (proportion of correct predictions)
average_accuracy <- mean(test_data$label == predicted_classes)
cat("Average Accuracy:", round(average_accuracy, 3), "\n")

