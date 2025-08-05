# Simulated dataset of students
student_data <- data.frame(
  StudyHours = c(5, 3, 8, 2, 9, 6, 4, 7, 1, 10),
  Attendance = c(80, 60, 90, 50, 95, 85, 70, 92, 40, 98),
  Result = c("Pass", "Fail", "Pass", "Fail", "Pass", "Pass", "Fail", "Pass", "Fail", "Pass")
)

# Convert Result to binary numeric variable
student_data$Result <- ifelse(student_data$Result == "Pass", 1, 0)

# Logistic regression model
logit_model <- glm(Result ~ StudyHours + Attendance, data = student_data, family = "binomial")

# Model summary
summary(logit_model)

# New student data
new_students <- data.frame(
  StudyHours = c(6, 2),
  Attendance = c(75, 55)
)

# Predict probability of passing
predicted_prob <- predict(logit_model, new_students, type = "response")
predicted_result <- ifelse(predicted_prob > 0.5, "Pass", "Fail")

data.frame(new_students, Predicted_Prob = predicted_prob, Predicted_Result = predicted_result)

library(ggplot2)
ggplot(student_data, aes(x = StudyHours, y = Attendance, color = factor(Result))) +
  geom_point(size = 4) +
  labs(title = "Student Performance", color = "Actual Result") +
  theme_minimal()
