R.version.string
update.packages(ask = FALSE)
install.packages("tidyverse")
install.packages("janitor")
install.packages("skimr")
install.packages("plotly")
install.packages("shiny")
install.packages("shinydashboard")
library(tidyverse)
library(janitor)
library(skimr)
library(plotly)
library(shiny)
library(shinydashboard)
# Import data set
getwd()
list.files()
heart <- read.csv("CVD Risk Assessment Dataset.csv")
#Explore data 
str(heart)
head(heart)
dim(heart)
names(heart)
heart <- clean_names(heart)
names(heart)
#Data cleaning
colSums(is.na(heart))
heart_clean <- na.omit(heart)
dim(heart_clean)
heart_clean <- distinct(heart_clean)
#Convert caategorical variables
heart_clean$sex <- as.factor(heart_clean$sex)

heart_clean$cvd_risk_level <- factor(
  heart_clean$cvd_risk_level,
  levels = c("LOW", "INTERMEDIARY", "HIGH")
)
#Save cleaned dataset
write.csv(
  heart_clean,
  "heart_clean.csv",
  row.names = FALSE
)

#Basic summary statistics
summary(heart_clean)
skim(heart_clean)
table(heart_clean$cvd_risk_level)
#cleaning negative ldl data
estimated_ldl_mg_d_l
names(heart_clean)
summary(heart_clean$estimated_ldl_mg_d_l)

sum(heart_clean$estimated_ldl_mg_d_l < 0, na.rm = TRUE)
heart_clean %>%
  filter(estimated_ldl_mg_d_l < 0)

heart_clean <- heart_clean %>%
  filter(estimated_ldl_mg_d_l >= 0)
summary(heart_clean$estimated_ldl_mg_dl)

write.csv(
  heart_clean,
  "heart_clean.csv",
  row.names = FALSE
)
#Data visualization
#CVD risk distribution
ggplot(
  heart_clean,
  aes(x = cvd_risk_level,
      fill = cvd_risk_level)
) +
  
  geom_bar() +
  
  labs(
    title = "Distribution of CVD Risk Levels",
    x = "Risk Level",
    y = "Count"
  ) +
  heme_minimal()
ggplot(
  heart_clean,
  aes(
    x = cvd_risk_level,
    fill = cvd_risk_level
  )
) +
  
  geom_bar() +
  
  scale_fill_manual(values = c(
    "LOW" = "blue",
    "INTERMEDIARY" = "green",
    "HIGH" = "red"
  )) +
  
  labs(
    title = "Distribution of CVD Risk Levels",
    x = "CVD Risk Level",
    y = "Count"
  ) +
  
  theme_minimal()
#Age v CVD risk

ggplot(
  heart_clean,
  aes(x = age,
      fill = cvd_risk_level)
) +
  
  geom_histogram(
    alpha = 0.5,
    position = "identity",
    binwidth = 5
  ) +
  
  scale_fill_manual(values = c(
    "HIGH" = "red",
    "INTERMEDIARY" = "green",
    "LOW" = "blue"
  )) +
  
  labs(
    title = "Age Distribution by CVD Risk Level",
    x = "Age",
    y = "Count"
  ) +
  
  theme_minimal()
ggsave("plot1.png")

#BMI Vs CVD risk

ggplot(
  heart_clean,
  aes(
    x = cvd_risk_level,
    y = bmi,
    fill = cvd_risk_level
  )
) +
  
  geom_boxplot() +
  
  scale_fill_manual(values = c(
    "HIGH" = "red",
    "INTERMEDIARY" = "green",
    "LOW" = "blue"
  )) +
  
  labs(
    title = "BMI vs CVD Risk Level",
    x = "CVD Risk Level",
    y = "BMI"
  ) +
  
  theme_minimal()
ggsave("plot1.png")
#Physical activity vs CVD risk

ggplot(
  heart_clean,
  aes(
    x = physical_activity_level,
    fill = cvd_risk_level
  )
) +
  
  geom_bar(position = "dodge") +
  
  scale_fill_manual(values = c(
    "HIGH" = "red",
    "INTERMEDIARY" = "green",
    "LOW" = "blue"
  )) +
  
  labs(
    title = "Physical Activity and CVD Risk",
    x = "Physical Activity Level",
    y = "Count"
  ) +
  
  theme_minimal()
ggsave("plot1.png")
#Smoking status and CVD risk
ggplot(
  heart_clean,
  aes(
    x = smoking_status,
    fill = cvd_risk_level
  )
) +
  
  geom_bar(position = "dodge") +
  
  scale_fill_manual(values = c(
    "HIGH" = "red",
    "INTERMEDIARY" = "green",
    "LOW" = "blue"
  )) +
  
  labs(
    title = "Smoking Status vs CVD Risk",
    x = "Smoking Status",
    y = "Count"
  ) +
  
  theme_minimal()
ggsave("plot1.png")

#Total Cholesterol vs CVD risk
ggplot(
  heart_clean,
  aes(
    x = cvd_risk_level,
    y = total_cholesterol_mg_d_l,
    fill = cvd_risk_level
  )
) +
  
  geom_boxplot() +
  
  scale_fill_manual(values = c(
    "HIGH" = "red",
    "INTERMEDIARY" = "green",
    "LOW" = "blue"
  )) +
  
  labs(
    title = "Total Cholesterol vs CVD Risk",
    x = "CVD Risk Level",
    y = "Cholesterol (mg/dL)"
  ) +
  
  theme_minimal()

ggsave("plot1.png")
# Blood pressure category vs CVD risk
ggplot(
  heart_clean,
  aes(
    x = blood_pressure_category,
    fill = cvd_risk_level
  )
) +
  
  geom_bar(position = "dodge") +
  
  scale_fill_manual(values = c(
    "HIGH" = "red",
    "INTERMEDIARY" = "green",
    "LOW" = "blue"
  )) +
  
  labs(
    title = "Blood Pressure Category vs CVD Risk Level",
    x = "Blood Pressure Category",
    y = "Number of Participants",
    fill = "CVD Risk Level"
  ) +
  
  theme_minimal()

p <- ggplot(
  heart_clean,
  aes(
    x = blood_pressure_category,
    fill = cvd_risk_level
  )
) +
  
  geom_bar(position = "dodge")

ggsave(
  "bp_vs_cvd.png",
  plot = p,
  width = 8,
  height = 6
)
# Creating shinny dashboard
#Installing packages
install.packages("shiny")
install.packages("shinydashboard")
install.packages("plotly")
#Loading packages
library(shiny)
library(shinydashboard)
library(ggplot2)
library(plotly)
library(dplyr)

#Save clean dataset
write.csv(
  heart_clean,
  "heart_clean.csv",
  row.names = FALSE
)
install.packages("rsconnect")
library(rsconnect)

rsconnect::setAccountInfo(name='adam-g',
                          token='9367300A5888EB5FDE40284ADCDE50D3',
                          secret='xgXXI9HPrzsrbyPv8JE6eZrtTon8Up56b6ZvQ/JE')

