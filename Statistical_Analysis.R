#Uploading packages
library(psych)
library(readxl)
library(dplyr)
library(readr)
library(tidyverse)
library(mediation)
library(ggplot2)
library(ggpubr)
library(pwr)

rm(list = ls())    
set.seed(2024)  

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






#-------------------------------------------------------------------------------------------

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
avg_quality <- mean(data$quality)
sd_quality <- sd(data$quality)
print(paste("Average Sleep Quality:", round(avg_quality, 2)))
print(paste("Standard Deviation of Sleep Quality:", round(sd_quality, 2)))

print(paste("Average Accuracy AFC1:", round(mean(data$AFC1)*100, 1), "SD:", round(sd(data$AFC1)*100, 1)))
print(paste("Average Accuracy AFC2:", round(mean(data$AFC2)*100, 1), "SD:", round(sd(data$AFC2)*100, 1)))

#------------------------------------------------------------------------------------------




#Did forgetting happen? AFC1 vs AFC2 and AFC2 vs chance (50%)
t.test(data$AFC1, data$AFC2, paired = TRUE)
t.test(data$AFC2, mu = 0.5)

#------------------------------------------------------------------------------------------


#Outlier (screen time): Q3 + 1.5*IQR and Cook's distance
Q1 <- quantile(data$Screen_time_hours, 0.25)
Q3 <- quantile(data$Screen_time_hours, 0.75)
Q3 + 1.5 * (Q3 - Q1)
cooks.distance(lm(Forgetting_Rate ~ Screen_time_hours, data = data))

#Without P08 (8 hours of screen time)
data_no_outlier <- data %>%
  filter(Participant.code != "P08")
cor.test(data_no_outlier$Screen_time_hours, data_no_outlier$Forgetting_Rate)
cor.test(data_no_outlier$Screen_time_hours, data_no_outlier$Forgetting_Rate, method = "spearman")
cor.test(data_no_outlier$Screen_time_hours, data_no_outlier$Sleep_time_hours, method = "spearman")



#Without P04 (the oldest participant)
data_no_oldest <- data %>%
  filter(Participant.code != "P04")
cor.test(data_no_oldest$Age, data_no_oldest$Forgetting_Rate, method = "spearman")

#------------------------------------------------------------------------------------------
#Power test
pwr.r.test(n = 12, sig.level = 0.05, power = 0.80)   # r ≈ 0.72
pwr.r.test(n = 12, r = 0.3, sig.level = 0.05)        # power ≈ 0.16
pwr.r.test(r = 0.3, sig.level = 0.05, power = 0.80)  # n ≈ 84


#------------------------------------------------------------------------------------------


#Split-half reliability of 2AFC (odd vs even trials, by order of presentation)
files1 <- paste0("Results1/2AFC_responses_", data$Participant.code, ".csv")
odd1 <- c()
even1 <- c()
for (f in files1) {
  d <- read.csv(f)
  i <- 1:nrow(d)
  odd1 <- c(odd1, mean(d$accuracy[i %% 2 == 1]))
  even1 <- c(even1, mean(d$accuracy[i %% 2 == 0]))
}
r1 <- cor(odd1, even1)
2 * r1 / (1 + r1) # Spearman-Brown, AFC1

files2 <- paste0("Results2/2AFC_responses_", data$Participant.code, ".csv")
odd2 <- c()
even2 <- c()
for (f in files2) {
  d <- read.csv(f)
  i <- 1:nrow(d)
  odd2 <- c(odd2, mean(d$accuracy[i %% 2 == 1]))
  even2 <- c(even2, mean(d$accuracy[i %% 2 == 0]))
}
r2 <- cor(odd2, even2)
2 * r2 / (1 + r2) # Spearman-Brown, AFC2


#------------------------------------------------------------------------------------------


####RESEARCH QUESTION №1: How does screen time influence children’s visual long-term memory?

#Creating plot
library(ggplot2)

ggplot(data = data, mapping = aes(x = Screen_time_hours, y = Forgetting_Rate)) +
  geom_point(size = 3, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  stat_cor(method = "spearman", cor.coef.name = "rho", r.accuracy = 0.01, p.accuracy = 0.001, family = "serif") +
  labs(
    x = "Total Screen Time (hours/day)",        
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
ggsave("Figure1.png", width = 5, height = 4, dpi = 300)

# RQ №1 Pearson
cor.test(data$Forgetting_Rate, data$Screen_time_hours)
print( corr.test(data$Forgetting_Rate, data$Screen_time_hours),short=FALSE) # shows if memory is affected by screen time (insignificant)

## Spearman
cor.test(data$Forgetting_Rate, data$Screen_time_hours, method = "spearman")
#----------------------------------------------------------------------------------------------



#### RQ № 1.2 : How does social media screen time influence children’s visual long-term memory?

#Plot
ggplot(data = data, mapping = aes(x = Media_time_hours, y = Forgetting_Rate)) +
  geom_point(size = 3.5, color = "black", alpha = 0.6) + 
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  stat_cor(method = "spearman", cor.coef.name = "rho", r.accuracy = 0.01, p.accuracy = 0.001, family = "serif") +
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
print( cor.test(data$Forgetting_Rate, data$Media_time_hours),short=FALSE) # shows if memory is affected by social media screen time (insignificant)


#SPEARMAN
cor.test(data$Media_time_hours, data$Forgetting_Rate, method = "spearman")
print( cor.test(data$Forgetting_Rate, data$Media_time_hours, method ="spearman"),short=FALSE) # shows if memory is affected by social media screen time (insignificant)

#--------------------------------------------------------------------------------------------



####RESEARCH QUESTION №2: How does sleep time influence children’s visual long-term memory?


#Plot
ggplot(data = data, mapping = aes(x = Sleep_time_hours, y = Forgetting_Rate)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  stat_cor(method = "spearman", cor.coef.name = "rho", r.accuracy = 0.01, p.accuracy = 0.001, family = "serif") +
  labs(
    x = "Sleep Duration (hours/night)",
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
ggsave("Figure1.png", width = 5, height = 4, dpi = 300)

#--------------------------------------------------------------------------------------------------



#RQ №2 PEARSON
cor.test(data$Forgetting_Rate, data$Sleep_time_hours)

## Spearman
cor.test(data$Forgetting_Rate, data$Sleep_time_hours, method = "spearman")


#####ADDITIONAAL QUESTIONS: General sample characteristics


####Does participant's age influence children’s visual long-term memory


#Plot
ggplot(data = data, mapping = aes(x = Age, y = Forgetting_Rate)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  stat_cor(method = "spearman", cor.coef.name = "rho", r.accuracy = 0.01, p.accuracy = 0.001, family = "serif") +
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
ggsave("Figure1.png", width = 5, height = 4, dpi = 300)

#Pearson
cor.test(data$Forgetting_Rate, data$Age)
print( corr.test(data$Forgetting_Rate, data$Age),short=FALSE) # shows if participant's age influence children’s memory (Positive, significant, maybe because of the outlier)
cor.test(data$Sleep_time_hours, data$Age)

#Spearman
cor.test(data$Forgetting_Rate, data$Age, method = "spearman")
cor.test(data$Sleep_time_hours, data$Age, method = "spearman")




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
  stat_cor(method = "spearman", cor.coef.name = "rho", r.accuracy = 0.01, p.accuracy = 0.001, family = "serif") +
  labs(
    x = "Sleep Quality Score (1-10)",
    y = "Sleep Duration (hours/night)"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )
ggsave("Figure1.png", width = 5, height = 4, dpi = 300)

#Pearson
corr.test(data$Sleep_time, data$quality)
print( corr.test(data$Sleep_time_hours, data$Age),short=FALSE)

#Spearman
cor.test(data$quality, data$Sleep_time_hours, method = "spearman")


#PEARSON (for Table 1)
cor.test(data$Screen_time_hours, data$Sleep_time_hours)

cor.test(data$Media_time_hours, data$Sleep_time_hours)

cor.test(data$Screen_time_hours, data$Age)

cor.test(data$Forgetting_Rate, data$quality)

cor.test(data$Screen_time_hours, data$quality)

cor.test(data$Age, data$quality)

cor.test(data$Age, data$Media_time_hours)


#SPEARMAN's CORRELATION TEST

cor.test(data$Forgetting_Rate, data$Screen_time_hours, method = "spearman") # shows if memory is affected by screen time (insignificant)

cor.test(data$Forgetting_Rate, data$Sleep_time_hours, method = "spearman") # shows if sleep enhances memory (insignificant result)

cor.test(data$Screen_time_hours, data$Sleep_time_hours, method = "spearman") # shows whether sleep time depends on screens (negative, not significant)

cor.test(data$Forgetting_Rate, data$Media_time_hours, method = "spearman") # shows if memory is affected by social media screen time (insignificant)

cor.test(data$Media_time_hours, data$Sleep_time_hours, method = "spearman") # no corr between sleep and social media screent time

cor.test(data$Screen_time_hours, data$Age, method = "spearman") # shows if screen time depends on age (positive, not significant)

cor.test(data$Sleep_time_hours, data$quality, method = "spearman")

cor.test(data$Age, data$Forgetting_Rate, method = "spearman") # shows if age affects memory (positive, significant, maybe because of the outlier)


#Plot Screen and Sleep 
ggplot(data = data, mapping = aes(x = Screen_time_hours, y = Sleep_time_hours)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  stat_cor(method = "spearman", cor.coef.name = "rho", r.accuracy = 0.01, p.accuracy = 0.001, family = "serif") +
  labs(
    x = "Daily Screen Time (hours)",
    y = "Sleep Duration (hours/night)"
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
  stat_cor(method = "spearman", cor.coef.name = "rho", r.accuracy = 0.01, p.accuracy = 0.001, family = "serif") +
  labs(
    x = "Social Media Screen Time (hours)",
    y = "Sleep Duration (hours/night)"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )



#--------------------------------------------------------------------------------------------


####MEDIATION

Model.M <- lm(Sleep_time_hours ~ Screen_time_hours, data=data)
Model.Y <- lm(Forgetting_Rate ~ Screen_time_hours + Sleep_time_hours, data=data)
summary(Model.M) # path a
summary(Model.Y) # path b
set.seed(2024)
results <- mediate(Model.M, Model.Y, treat="Screen_time_hours", mediator="Sleep_time_hours", boot=TRUE, sims=5000)
summary(results)
# No mediation found: Sleep time does not mediate the effect of Screen time on Forgetting rate


Model.M2 <- lm(Sleep_time_hours ~ Media_time_hours, data=data)
Model.Y2 <- lm(Forgetting_Rate ~ Media_time_hours + Sleep_time_hours, data=data)
set.seed(2024)
results2 <- mediate(Model.M2, Model.Y2, treat="Media_time_hours", mediator="Sleep_time_hours", boot=TRUE, sims=5000)
summary(results2)
# No mediation found: Sleep time does not mediate the effect of Social media Screen time on Forgetting rate




Model.Y3 <- lm(Forgetting_Rate ~ Age + Sleep_time_hours, data=data)
Model.M3 <- lm(Sleep_time_hours ~ Age, data=data)
set.seed(2024)
results3 <- mediate(Model.M3, Model.Y3, treat="Age", mediator="Sleep_time_hours", boot=TRUE, sims=5000)
summary(results3)
# No mediation found: Sleep time does not mediate the effect of Age on Forgetting rate, Age has a direct effect on Forgetting rate!



#-------------------------------------------------------------------------------------------



# --- EXTRA ANALYSIS: SLEEP QUALITY ---
print("--- EXTRA: Deep Dive into Sleep Quality ---")

# 1. QUALITY vs MEMORY 
ggplot(data = data, mapping = aes(x = quality, y = Forgetting_Rate)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  stat_cor(method = "spearman", cor.coef.name = "rho", r.accuracy = 0.01, p.accuracy = 0.001, family = "serif") +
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
cor.test(data$Forgetting_Rate, data$quality, method = "spearman")


# 2. SCREEN TIME and SLEEP QUALITY
ggplot(data = data, mapping = aes(x = Screen_time_hours, y = quality)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  stat_cor(method = "spearman", cor.coef.name = "rho", r.accuracy = 0.01, p.accuracy = 0.001, family = "serif") +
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
cor.test(data$Screen_time_hours, data$quality, method = "spearman")


# 3. AGE and QUALITY 
print("Correlation: Age and Quality")
cor.test(data$Age, data$quality, method = "spearman")

ggplot(data = data, mapping = aes(x = Age, y = quality)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  stat_cor(method = "spearman", cor.coef.name = "rho", r.accuracy = 0.01, p.accuracy = 0.001, family = "serif") +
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
  stat_cor(method = "spearman", cor.coef.name = "rho", r.accuracy = 0.01, p.accuracy = 0.001, family = "serif") +
  labs(
    x = "Subjective Sleep Quality Score (1-10)",
    y = "Sleep Duration (hours/night)"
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
  stat_cor(method = "spearman", cor.coef.name = "rho", label.x = 10.85, r.accuracy = 0.01, p.accuracy = 0.001, family = "serif") +
  labs(
    x = "Age (years)",
    y = "Social Media App Time (hours/day)"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )
ggsave("Figure7.png", width = 5, height = 4, dpi = 300)
cor.test(data$Age, data$Media_time_hours, method = "spearman")




ggplot(data = data, mapping = aes(x = Age, y = Sleep_time_hours)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  stat_cor(method = "spearman", cor.coef.name = "rho", r.accuracy = 0.01, p.accuracy = 0.001, family = "serif") +
  labs(
    x = "Age (years)",
    y = "Sleep Duration (hours/night)"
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
ggsave("Figure1.png", width = 5, height = 4, dpi = 300)



ggplot(data = data, mapping = aes(x = Age, y = Screen_time_hours)) +
  geom_point(size = 4, color = "black", alpha = 0.6) +
  geom_smooth(method = "lm", color = "black", se = FALSE, linewidth = 1) +
  stat_cor(method = "spearman", cor.coef.name = "rho", r.accuracy = 0.01, p.accuracy = 0.001, family = "serif") +
  labs(
    x = "Age (years)",
    y = "Total Screen Time (hours/day)"
  ) +
  theme_classic(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_blank(),
    axis.title.x = element_text(color = "black", margin = margin(t = 10)),
    axis.title.y = element_text(color = "black", margin = margin(r = 10)),
    axis.text = element_text(color = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )
ggsave("Figure1.png", width = 5, height = 4, dpi = 300)

ggplot(data=data, aes(x = Gender, fill = Gender)) +
  geom_bar()


# END OF EXTRA ANALYSIS


#END OF THE STATYSTICAL ANALYSIS
