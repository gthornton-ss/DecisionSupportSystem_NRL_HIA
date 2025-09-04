## Logistic regression model preparation and training

# Load packages ----
library(tidyverse)

# Load data ----
concussion_data <- read_csv("/home/gthornton1999/VU/4. Decision Making/DecisionSupportSystem/Assignment_3_Eg_Data - Sheet1.csv")

# Wrangle data ----

# remove my calculation columns
concussion_data <- concussion_data %>% 
  subset(select = -c(...10,...11))
# rename columns
colnames(concussion_data) <- c(
  "Player",
  "Date",
  "SCAT_Score",
  "Symptom_Score",
  "LOC",
  "Previous_Concussions",
  "Balance_Error_Score",
  "Headache_Severity",
  "Outcome"
)

# Convert relevant columns to correct types
concussion_data$Outcome <- factor(concussion_data$Outcome, levels = c("Not Concussed", "Concussed"))
concussion_data$LOC <- factor(concussion_data$LOC, levels = c("No", "Yes"))

# check other variables are numeric
concussion_data$SCAT_Score <- as.numeric(concussion_data$SCAT_Score)
concussion_data$Symptom_Score <- as.numeric(concussion_data$Symptom_Score)
concussion_data$Previous_Concussions <- as.numeric(concussion_data$Previous_Concussions)
concussion_data$Balance_Error_Score <- as.numeric(concussion_data$Balance_Error_Score)
concussion_data$Headache_Severity <- as.numeric(concussion_data$Headache_Severity)

# explore data
summary(concussion_data)
table(concussion_data$Outcome)

# Split data into training and testing
set.seed(123)  # for reproducibility
library(caret)

train_index <- createDataPartition(concussion_data$Outcome, p = 0.8, list = FALSE)
train_data <- concussion_data[train_index, ]
test_data <- concussion_data[-train_index, ]

# Train data ----
model <- glm(Outcome ~ SCAT_Score + Symptom_Score + LOC + Previous_Concussions +
               Balance_Error_Score + Headache_Severity,
             data = train_data, family = binomial)
summary(model)


# Test model ----
# Predict probabilities
pred_probs <- predict(model, newdata = test_data, type = "response")

# Convert to predicted classes (threshold 0.5)
pred_classes <- ifelse(pred_probs > 0.5, "Concussed", "Not Concussed")
pred_classes <- factor(pred_classes, levels = levels(test_data$Outcome))

# Confusion matrix
confusionMatrix(pred_classes, test_data$Outcome)


# save model ----
# so can implement it into the shiny app
saveRDS(model, "logistic_model.rds")






