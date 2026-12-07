library(dplyr)
library(jmv)

loaded_objects <- load(file.choose())
survey <- get(loaded_objects[1])

table(survey[["V3624"]], useNA = "ifany")
table(survey[["V3179"]], useNA = "ifany")

analysis_data <- survey %>%
  rename(social_media = V3624, grades = V3179) %>%
  filter(!is.na(social_media), !is.na(grades))

nrow(analysis_data)
table(analysis_data$social_media)
table(analysis_data$grades)

table(analysis_data$social_media, analysis_data$grades)

analysis_data <- analysis_data %>%
  mutate(
    social_media_score = as.integer(social_media), 
    grade_score = as.integer(grades)
  )

Correlations <- corrMatrix(
  analysis_data, 
  vars = vars(social_media_score, grade_score), 
  n = TRUE
)
Correlations

grade_counts <- table(analysis_data$social_media, analysis_data$grades)

grade_percent <- 100 * prop.table(grade_counts, margin = 1)
a_percent <- grade_percent[, 8] + grade_percent[, 9]

plot(1:7, a_percent, 
     xaxt = "n", ylim = c(0, 100), pch = 19, 
     xlab = "Daily time spent on social media", 
     ylab = "Students reporting A or A- (%)")

axis(1, at = 1:7, 
     labels = c("None", "<1 hr", "1-2 hr", "3-4 hr",
                "5-6 hr", "7-8 hr", "9+ hr"))