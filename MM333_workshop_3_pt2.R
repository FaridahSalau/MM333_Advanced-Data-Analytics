#Load
library(broom)
library(effectsize)
library(rstatix)
library(car)
library(tidyverse)

#Set WD
#import 
stores <- read_csv("MM333_week3_regression.csv", show_col_types = FALSE) %>%
  mutate(region = factor(region, levels = c("South", "North", "East", "West")))

#Activity 1: Comparing Two Regions with a t Test

# Keep only South and North stores
sn <- stores %>%
  filter(region %in% c("South", "North")) %>%
  mutate(region = droplevels(region))

# Descriptive statistics by region
sn %>%
  group_by(region) %>%
  summarise(n = n(),
            mean_wait = mean(wait_time_minutes),
            sd_wait = sd(wait_time_minutes))

# Boxplot
ggplot(sn, aes(x = region, y = wait_time_minutes)) +
  geom_boxplot() +
  labs(title = "Waiting Time by Region",
       x = "Region",
       y = "Waiting time (minutes)") +
  theme_minimal()

# Student t test (equal variances assumed)
t.test(wait_time_minutes ~ region, data = sn, var.equal = TRUE)

# Check equality of variances
leveneTest(wait_time_minutes ~ region, data = sn)


#2: The t Test as a Regression

# Create the dummy variable
sn <- sn %>%
  mutate(north = ifelse(region == "North", 1, 0))

# Check the coding
sn %>% count(region, north)

# Regression with the dummy variable
model_t <- lm(wait_time_minutes ~ north, data = sn)
summary(model_t)
confint(model_t, level = 0.95)

# R can create the dummy for you
model_t2 <- lm(wait_time_minutes ~ region, data = sn)
summary(model_t2)

#3: Comparing Four Regions with ANOVA

# Descriptive statistics by region
stores %>%
  group_by(region) %>%
  summarise(n = n(),
            mean_wait = mean(wait_time_minutes),
            sd_wait = sd(wait_time_minutes))

# Boxplot
ggplot(stores, aes(x = region, y = wait_time_minutes)) +
  geom_boxplot() +
  labs(title = "Waiting Time by Region",
       x = "Region",
       y = "Waiting time (minutes)") +
  theme_minimal()

# One way ANOVA
model_aov <- aov(wait_time_minutes ~ region, data = stores)
summary(model_aov)

# Effect size (eta squared)
eta_squared(model_aov)

# Check equality of variances
leveneTest(wait_time_minutes ~ region, data = stores)

#4 : ANOVA as a regression 
# Regression with region as a factor
model_anova <- lm(wait_time_minutes ~ region, data = stores)
summary(model_anova)

# ANOVA table from the regression model
anova(model_anova)

# See the dummy variables R created
head(model.matrix(model_anova))

# Make East the reference group
stores_east <- stores %>%
  mutate(region = relevel(region, ref = "East"))

model_east <- lm(wait_time_minutes ~ region, data = stores_east)
summary(model_east)

#5: Interpreting and Communicating the Results
plot(model_anova) 