#install packages that would be needed for this analysiss
install.packages(c("tidyverse", "caret", "randomForest", "e1071", "lubridate", "pROC"))
#Load them
library(tidyverse)
library(caret)
library(ggplot2)
library(randomForest)
library(e1071)
library(pROC)
#Loading the data intothe env
Health_data <- read.csv("C:/Users/USER/Downloads/archive/dirty_v3_path.csv")
#Preview data, look foroutliers to clean
head(Health_data)
view(Health_data)
glimpse(Health_data)
summary(Health_data)
#just to hek the row and columns i have and alsonumbr of empty olumns
nrow(Health_data); ncol(Health_data)
map_df(Health_data, ~ sum(is.na(.)))       
map_df(Health_data, ~ n_distinct(.)) 
map(Health_data, ~ head(unique(.), 10)) #to limit the numbr of unique valus in a case whee you expect 2 unique values and youre seeing 4 or more this will helpwhn cleaningthe data
#Just visualize toalsose outliers and co
ggplot(Health_data, aes(x = BMI)) + geom_histogram(bins=30)
ggplot(Health_data, aes(x = factor(Gender), y = BMI)) +
  geom_boxplot() +
  labs(title = "BMI Distribution by Gender",
       x = "Gender", y = "BMI")
ggplot(Health_data, aes(x = factor(Stress.Level), y = Sleep.Hours)) +
  geom_boxplot() +
  labs(title = "Stress Distribution by Sleep",
       x = "Stress", y = "Slleep")
#Now to cleaning the data,most important;removes duplicates, rmove empty or na, fi the data typs in this case we are clear
Health_data_clean <- distinct(Health_data)
# need to replace empty strings with NA soits asier to clean
Health_data_clean[Health_data_clean == ""] <- NA
# Depending on what we want we mightnot clen all:remove all rows with NA again
Health_data_clean <- na.omit(Health_data_clean)
summary(Health_data_clean)
#I see i have a negative value in stress level wanna chekitout
filter(Health_data_clean, Stress.Level < 0)
#removingthemfrom th dataset
Health_data_clean <- Health_data_clean %>%
  filter(
    Stress.Level >= 0 |is.na(Stress.Level),
    Diet.Score >= 0 | is.na(Diet.Score),
    Physical.Activity >= 0 | is.na(Physical.Activity),
    Triglycerides >= 0 | is.na(Triglycerides)
  )
#Deleting an unrelated /useless column 
Health_data_clean$noise_col <- NULL
Health_data_clean$random_notes <- NULL

binary_cols <- c("Smoking", "Alcohol", "Family.History")

Health_data_clean <- Health_data_clean %>%
  mutate(
    Gender = factor(Gender),
    Medical.Condition = factor(Medical.Condition),
    across(all_of(binary_cols), ~ factor(ifelse(. == 1, "Yes", "No"),
                                         levels = c("No", "Yes")))
  )

Health_data_clean <- Health_data_clean %>%
  mutate(
    BP_Category = cut(
      Blood.Pressure,
      breaks = c(-Inf, 120, 130, 140, 180, Inf),  # thresholds
      labels = c("Normal", "Elevated", "Stage 1", "Stage 2", "Hypertensive Crisis"),
      right = FALSE  # intervals are [a, b)
    )
  )
Health_data_clean <- Health_data_clean %>%
  mutate(
    Age_Category = cut(
      Age,
      breaks = c(-Inf, 30, 44,90, Inf),  # thresholds
      labels = c("Young", "young adult", "Aldult", "Old"),
      right = FALSE  # intervals are [a, b)
    )
  )
#Glucose
Health_data_clean <- Health_data_clean %>%
  mutate(
    Glucose_Category = cut(Glucose,
                               breaks = c(-Inf, 70, 99, 125, Inf),
                               labels = c("Low", "Normal", "Prediabetes", "Diabetes"),
                           right = FALSE  # intervals are [a, b)
    )
  )

#BMI
Health_data_clean <- Health_data_clean %>%
  mutate(
    BMI_Category = cut(BMI,
                           breaks = c(-Inf, 18.5, 24.9, 29.9, 34.9, 39.9, Inf),
                           labels = c("Underweight", "Normal", "Overweight", "Obese I", "Obese II", "Obese III"),
                           right = FALSE  # intervals are [a, b)
)
)

#Oxygen Saturation
Health_data_clean <- Health_data_clean %>%
  mutate(
    Oxygen_Category = cut(Oxygen.Saturation,
                          breaks = c(-Inf, 90, 94, 100, Inf),
                          labels = c("Low", "Borderline", "Normal", "Normal"),
                          right = FALSE  # intervals are [a, b)
)
)

#Cholesterol
Health_data_clean <- Health_data_clean %>%
  mutate(
    cholesterol_Category =cut(Cholesterol,
                            breaks = c(-Inf, 200, 239, Inf),
                            labels = c("Desirable", "Borderline high", "High"),
                            right = FALSE  # intervals are [a, b)
)
)
#Triglycerides
Health_data_clean <- Health_data_clean %>%
  mutate(
    Triglyceride_Category = cut(Triglycerides,
                            breaks = c(-Inf, 150, 199, 499, Inf),
                            labels = c("Normal", "Borderline high", "High", "Very high"),
                            right = FALSE  # intervals are [a, b)
)
)

#HbA1c
Health_data_clean <- Health_data_clean %>%
  mutate(
    HbA1c_Category = cut(HbA1c,
                             breaks = c(-Inf, 5.7, 6.4, Inf),
                             labels = c("Normal", "Prediabetes", "Diabetes"),
                             right = FALSE  # intervals are [a, b)
)
)

Health_data_clean <- Health_data_clean %>%
  mutate(
    Sleep_Category =cut(Sleep.Hours,
                             breaks = c(-Inf, 6, 8, Inf),
                             labels = c("Insufficient", "Normal", "Excess"),
                             right = FALSE  # intervals are [a, b)
)
)

#Physical Activity
Health_data_clean <- Health_data_clean %>%
  mutate(
    Physical_Category = cut(Physical.Activity,
                          breaks = c(-Inf, 4, 8, 13,Inf),
                          labels = c("Low", "Moderate", "High", "High"),
                          right = FALSE  # intervals are [a, b)
)
)

#Diet Score
Health_data_clean <- Health_data_clean %>%
  mutate(
    DietScore_Category =cut(Diet.Score,
                            breaks = c(-Inf, 3, 6, Inf),
                            labels = c("Poor", "Average", "Good"),
                            right = FALSE  # intervals are [a, b)
))
# Step 3: Split into train and test
set.seed(123) 
train_index <- createDataPartition(Health_data_clean$LengthOfStay, p = 0.8, list = FALSE)
train <- Health_data_clean[train_index, ] test <- Health_data_clean[-train_index, ]
# Step 4: Train regression model 
model <- train( LengthOfStay ~ ., 
                data = train, 
                method = "lm" # linear regression; could also try "rf" for random forest 
                )
train$LengthOfStay <- as.numeric(train$LengthOfStay) 
test$LengthOfStay <- as.numeric(test$LengthOfStay) 
# Step 5: Evaluate model 
pred <- predict(model, newdata = test) 
postResample(pred, test$LengthOfStay) 
test$pred <- pred
test$error <- abs(test$LengthOfStay - test$pred)# absolute error 
#predicted vs actual with errorsshowing 
ggplot(test, aes(x = LengthOfStay, y = pred)) + 
  geom_point(aes(color = error), alpha = 0.7) + 
  scale_color_gradient(low = "blue", high = "red") + 
  geom_abline(slope = 1, intercept = 0, color = "black", linetype = "dashed") + 
  labs(title = "Predicted vs Actual Length of Stay", x = "Actual LengthOfStay", y = "Predicted LengthOfStay", color = "Absolute Error") + 
  theme_minimal()