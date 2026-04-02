#Uploading packages
library(psych)
library(readxl)
library(dplyr)
library(readr)
library(tidyverse)
library(mediation)
library(ggplot2)

#Importing Dataset
data<-read.csv("Participant_Metrics_Data - Sheet1.csv")
#view(data)

# Check whether everything is fine
head(data)



# Forgetting rate
data$AFC1<-as.numeric(gsub("%", "", data$AFC1))/100
data$AFC2<-as.numeric(gsub("%", "", data$AFC2))/100
data$Forgetting_Rate = (data$AFC1 - data$AFC2) / data$AFC1


# Adjustments
data$Sleep_time_hours = data$Sleep.time.min./60
data$Screen_time_hours=data$Overall.screen.time..min./60
data$Media_time_hours=data$Social.media.screen.time..min./60
# data=na.omit(data) 
data <- data %>% 
  filter(Screen_time_hours > 0)
data <- data %>% 
  filter(Sleep_time_hours > 0)
print(data)
data$Gender<-data$Column.2
data$Gender<-as.factor(data$Gender)
data$Column.2<-NULL






-------------------------------------------------------------------------------------------

#AVERAGES 
avg_screen_time <- mean(data$Screen_time_hours)
sd_screen_time <- sd(data$Screen_time_hours)
print(paste("Average Screen Time (hours/day):", round(avg_screen_time, 2)))
print(paste("Standard Deviation of Screen Time:", round(sd_screen_time, 2)))

avg_sleep_time <- mean(data$Sleep_time_hours)
sd_sleep_time <- sd(data$Sleep_time_hours)
print(paste("Average Sleep Time (hours/day):", round(avg_sleep_time, 2)))
print(paste("Standard Deviation of Sleep Time:", round(sd_sleep_time, 2)))

avg_forgetting_rate <- mean(data$Forgetting_Rate)
sd_forgetting_rate <- sd(data$Forgetting_Rate)
print(paste("Average Forgetting Rate:", round(avg_forgetting_rate, 4)))
sd_forgetting_rate <- sd(data$Forgetting_Rate)

avg_media_time <- mean(data$Media_time_hours)
sd_media_time <- sd(data$Media_time_hours)
print(paste("Average Social Media Screen Time (hours/day):", round(avg_media_time,
2)))
print(paste("Standard Deviation of Social Media Screen Time:", round(sd_media_time,
2)))
print(paste("Standard Deviation of Forgetting Rate:", round(sd_forgetting_rate, 4)))
avg_age <- mean(data$Age)
sd_age <- sd(data$Age)
print(paste("Average Age (years):", round(avg_age, 2)))
print(paste("Standard Deviation of Age:", round(sd_age, 2)))

------------------------------------------------------------------------------------------


####RESEARCH QUESTION №1: How does screen time influence children’s visual long-term memory?

#Creating plot
library(ggplot2)

ggplot(data = data, mapping = aes(x = Screen_time_hours, y = Forgetting_Rate)) +
  geom_point(size = 3, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  labs(
    x = "Overall Screen Hours (hours/day)",        
    y = "Forgetting Rate"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(size = 12, color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(size = 12, color = "black", margin = margin(r = 10)),
    axis.text = element_text(size = 11, color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )

# RQ №1 Pearson
cor.test(data$Forgetting_Rate, data$Screen_time_hours)
print( corr.test(data$Forgetting_Rate, data$Screen_time_hours),short=FALSE) # shows if memory is affected by screen time (insignificant)
----------------------------------------------------------------------------------------------



#### RQ № 1.2 : How does social media screen time influence children’s visual long-term memory?

#Plot
ggplot(data = data, mapping = aes(x = Media_time_hours, y = Forgetting_Rate)) +
  geom_point(size = 3.5, color = "black", alpha = 0.6) + 
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  labs(
    x = "Social Media Screen Hours (hours/day)",
    y = "Forgetting Rate"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )


#PEARSON
cor.test(data$Media_time_hours, data$Forgetting_Rate)
print( corr.test(data$Forgetting_Rate, data$Media_time_hours),short=FALSE) # shows if memory is affected by social media screen time (insignificant)



--------------------------------------------------------------------------------------------



####RESEARCH QUESTION №2: How does sleep time influence children’s visual long-term memory?


#Plot
ggplot(data = data, mapping = aes(x = Sleep_time_hours, y = Forgetting_Rate)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  labs(
    x = "Sleep Hours (hours/day)",
    y = "Forgetting Rate"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )


--------------------------------------------------------------------------------------------------



#RQ №2 PEARSON
cor.test(data$Forgetting_Rate, data$Sleep_time_hours)


#####ADDITIONAAL QUESTIONS: General sample characteristics


####Does participant's age influence children’s visual long-term memory


#Plot
ggplot(data = data, mapping = aes(x = Age, y = Forgetting_Rate)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  labs(
    x = "Age (years)",
    y = "Forgetting Rate"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )


#Pearson
cor.test(data$Forgetting_Rate, data$Age)
print( corr.test(data$Forgetting_Rate, data$Age),short=FALSE) # shows if participant's age influence children’s memory (Positive, significant, maybe because of the outlier)
cor.test(data$Sleep_time_hours, data$Age)




#####Does participant's gender influence children’s visual long-term memory?
ggplot(data = data, mapping = aes(x = Gender, y = Forgetting_Rate)) +
  geom_boxplot(outlier.shape = NA, color = "black") +
  geom_jitter(width = 0.2, size = 3, color = "black", alpha = 0.5) +
  labs(
    x = "Gender",
    y = "Forgetting Rate"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    legend.position = "none",
    plot.margin = margin(15, 15, 15, 15)
  )


####Does participant's sleep quality correlates with their sleep duration?

#Plot
ggplot(data = data, mapping = aes(x = quality, y = Sleep_time_hours)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  labs(
    x = "Sleep Quality Score",
    y = "Sleep Duration (hours)"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )


#Pearson
corr.test(data$Sleep_time, data$quality)
print( corr.test(data$Sleep_time_hours, data$Age),short=FALSE)




#PEARSON's CORRELATION TEST
corr.test(data$Forgetting_Rate, data$Screen_time_hours)
print( corr.test(data$Forgetting_Rate, data$Screen_time_hours),short=FALSE) # shows if memory is affected by screen time (insignificant)

corr.test(data$Forgetting_Rate, data$Sleep_time_hours)
print( corr.test(data$Forgetting_Rate, data$Sleep_time_hours),short=FALSE) # shows if sleep enhances memory (insignificant result)

corr.test(data$Screen_time_hours, data$Sleep_time_hours)
print( corr.test(data$Screen_time_hours, data$Sleep_time_hours),short=FALSE) # shows whether sleep time depends on screens (negative, approaching significance)

corr.test(data$Forgetting_Rate, data$Media_time_hours)
print( corr.test(data$Forgetting_Rate, data$Media_time_hours),short=FALSE) # shows if memory is affected by social media screen time (insignificant)

corr.test(data$Media_time_hours, data$Sleep_time_hours)
print(corr.test(data$Media_time_hours, data$Sleep_time_hours), short=FALSE) # no corr between sleep and social media screent time

corr.test(data$Screen_time_hours, data$Age)
print( corr.test(data$Age, data$Screen_time_hours),short=FALSE) # shows if screen time depends on age (positive, significant)

corr.test(data$Sleep_time_hours, data$quality)
print( corr.test(data$Sleep_time_hours, data$quality),short=FALSE) 
corr.test(data$Age, data$Forgetting_Rate)
print( corr.test(data$Age, data$Forgetting_Rate),short=FALSE) # shows if age affects memory (positive, significant, maybe because of the outlier)


#Plot Screen and Sleep 
ggplot(data = data, mapping = aes(x = Screen_time_hours, y = Sleep_time_hours)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  labs(
    x = "Daily Screen Time (hours)",
    y = "Sleep Duration (hours)"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )





#Plot Media Screen and Sleep
ggplot(data = data, mapping = aes(x = Media_time_hours, y = Sleep_time_hours)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  labs(
    x = "Social Media Screen Time (hours)",
    y = "Sleep Duration (hours)"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )



--------------------------------------------------------------------------------------------


####MEDIATION

Model.M <- lm(Sleep_time_hours ~ Screen_time_hours, data=data)
Model.Y <- lm(Forgetting_Rate ~ Screen_time_hours + Sleep_time_hours, data=data)
results <- mediate(Model.M, Model.Y, treat="Screen_time_hours", mediator="Sleep_time_hours", boot=TRUE, sims=500)
summary(results)
# Mediation theoretically found: Sleep time mediates the effect of Screen time on Forgetting rate (negative indirect effect, 39% of total effect is mediated)



Model.M2 <- lm(Sleep_time_hours ~ Media_time_hours, data=data)
Model.Y2 <- lm(Forgetting_Rate ~ Media_time_hours + Sleep_time_hours, data=data)
results2 <- mediate(Model.M2, Model.Y2, treat="Media_time_hours", mediator="Sleep_time_hours", boot=TRUE, sims=500)
summary(results2)
# No mediation found: Sleep time does not mediate the effect of Social media Screen time on Forgetting rate




Model.Y3 <- lm(Forgetting_Rate ~ Age + Sleep_time_hours, data=data)
Model.M3 <- lm(Sleep_time_hours ~ Age, data=data)
results3 <- mediate(Model.M3, Model.Y3, treat="Age", mediator="Sleep_time_hours", boot=TRUE, sims=500)
summary(results3)
# No mediation found: Sleep time does not mediate the effect of Age on Forgetting rate, Age has a direct effect on Forgetting rate!



-------------------------------------------------------------------------------------------
  
  
  
# --- EXTRA ANALYSIS: SLEEP QUALITY ---
print("--- EXTRA: Deep Dive into Sleep Quality ---")

# 1. QUALITY vs MEMORY 
ggplot(data = data, mapping = aes(x = quality, y = Forgetting_Rate)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  labs(
    x = "Subjective Sleep Quality Score (1-10)",
    y = "Forgetting Rate"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )

print("Correlation: Quality and Memory")
print(corr.test(data$Forgetting_Rate, data$quality), short=FALSE)


# 2. SCREEN TIME and SLEEP QUALITY
ggplot(data = data, mapping = aes(x = Screen_time_hours, y = quality)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  labs(
    x = "Daily Screen Time (hours)",
    y = "Sleep Quality Score (1-10)"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )

print("Correlation: Screen Time and Quality")
print(corr.test(data$Screen_time_hours, data$quality), short=FALSE)


# 3. AGE and QUALITY 
print("Correlation: Age and Quality")
print(corr.test(data$Age, data$quality), short = FALSE)

ggplot(data = data, mapping = aes(x = Age, y = quality)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  labs(
    x = "Age (years)",
    y = "Sleep Quality Score (1-10)"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )
# No significant correlation found between Age and Sleep Quality

print(corr.test(data$Age, data$Sleep_time_hours), short=FALSE)

lm_age_sleep <- lm(Sleep_time_hours ~ Age, data=data)
summary(lm_age_sleep)


# 4. SLEEP QUALITY vs SLEEP DURATION 
ggplot(data = data, mapping = aes(x = quality, y = Sleep_time_hours)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  labs(
    x = "Subjective Sleep Quality Score (1-10)",
    y = "Sleep Duration (hours)"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )
cor.test(data$quality, data$Sleep_time_hours)

#----------Age vs. Enntertainment screen time
ggplot(data = data, mapping = aes(x = Age, y = Media_time_hours)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  labs(
    x = "Age (years)",
    y = "Entertainment Screen Time (hours/day)"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )
corr.test(data$Age, data$Media_time_hours)





ggplot(data = data, mapping = aes(x = Age, y = Sleep_time_hours)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  labs(
    x = "Age (years)",
    y = "Sleep Duration (hours)"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )
corr.test(data$Age, data$Sleep_time_hours)



ggplot(data=data, aes(x = Gender, fill = Gender)) +
  geom_bar()


# END OF EXTRA ANALYSIS



