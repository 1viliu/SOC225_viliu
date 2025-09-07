# Vincent Liu
# SOC 225A
# Final Data Project

### 0. Import Libraries ###

library(tidyverse)
library(rpart)
library(rpart.plot)
library(readxl)
library(rsample)

### 1. Load & Clean Data ###

df <- read_excel('/Users/viliu/Desktop/curr_courses/soc225_summer25/final/dataset-uci.xlsx')
# Set as categorical
df$Gender <- factor(df$Gender, levels = c(0, 1), labels = c("Male", "Female"))
df$`Gallstone Status` <- factor(df$`Gallstone Status`, levels = c(0, 1), labels = c("Yes", "No"))
df$Comorbidity <- factor(df$Comorbidity, levels = c(0, 1, 2, 3), labels = c("No", "One", "Two", "Three+"))
df$`Coronary Artery Disease (CAD)` <- factor(df$`Coronary Artery Disease (CAD)`, levels = c(0, 1), labels = c("No", "Yes"))
df$Hypothyroidism <- factor(df$Hypothyroidism, levels = c(0, 1), labels = c("No", "Yes"))
df$Hyperlipidemia <- factor(df$Hyperlipidemia, levels = c(0, 1), labels = c("No", "Yes"))
df$`Diabetes Mellitus (DM)` <- factor(df$`Diabetes Mellitus (DM)`, levels = c(0, 1), labels = c("No", "Yes"))
df$`Hepatic Fat Accumulation (HFA)` <- factor(df$`Hepatic Fat Accumulation (HFA)`, 
                                              levels = c(0, 1, 2, 3, 4), labels = c("No", "Mild", "Moderate", "Severe", "Very Severe"))

### 2. Checking Columns ###
head(df)
summary(df)

# Distribution of Age
df %>%
  ggplot(aes(x = Age, fill = Gender)) +
  geom_histogram(position = "identity", alpha = 0.65) +
  labs(
    title = 'Distribution of Age by Sex',
    x = 'Age',
    y = 'Count',
    fill = 'Sex'
  ) + 
  theme_classic() +
  scale_fill_manual(values = c("Male" = "dodgerblue", "Female" = "firebrick"))

# Gallstone split between Male vs Female
df %>%
  ggplot(aes(x = Gender, fill = `Gallstone Status`)) +
  geom_bar() +
  geom_text(stat = "count", aes(label = ..count..),
            position = position_stack(vjust = 0.5), color = "white") +
  labs(
    title = 'Gallstone Status between Male vs Female',
    x = 'Sex',
    y = 'Count',
  ) +
  theme_classic() +
  scale_fill_manual(values = c("Yes" = "dodgerblue", "No" = "gray70"))

# Gallstones by Age
df %>%
  filter(`Gallstone Status` == 'Yes') %>%
  ggplot(aes(x = Age)) +
  geom_histogram(binwidth = 5, fill = "grey") +
    geom_vline(xintercept = mean(df$Age[df$`Gallstone Status` == 'Yes']), color = "red") +
    geom_vline(xintercept = median(df$Age[df$`Gallstone Status` == 'Yes']), color = "blue") +
  labs(
    title = "Gallstones Diagnosis by Age",
    x = "Age",
    y = "Count"
  ) +
  theme_classic()

mean_age <- mean(df$Age[df$`Gallstone Status` == 'Yes']) # 47.63
median_age <- median(df$Age[df$`Gallstone Status` == 'Yes']) # 49

## 3. Building a Model ##
set.seed(5)

split <- initial_split(df, prop = 0.75, strata = `Gallstone Status`) # 75/25 stratified
train_df <- training(split); test_df <- testing(split)

tree <- rpart(`Gallstone Status` ~ ., data = train_df, method = "class")
rpart.plot(tree)

pred <- predict(tree, newdata = test_df, type = "class")
table(pred, test_df$`Gallstone Status`)
mean(pred == test_df$`Gallstone Status`) * 100 # 72.84% Accuracy

tree$variable.importance

# Checking pruning tree
for(i in seq(0, 0.05, by = 0.005)) {
  pruned_tree <- prune(tree, cp = i)
  
  # Finding predictions
  pruned_pred <- predict(pruned_tree, newdata = test_df, type = "class")
  
  # Printing accuracy
  print(c(i, mean(pruned_pred == test_df$`Gallstone Status`)))
}

pruned_tree <- prune(tree, cp = 0.03)
rpart.plot(pruned_tree)

# Printing accuracy
pred2 <- predict(pruned_tree, newdata = test_df, type = "class")
table(pred2, test_df$`Gallstone Status`)
mean(pred2 == test_df$`Gallstone Status`) * 100 # 75.3% Accuracy

pruned_tree$variable.importance

