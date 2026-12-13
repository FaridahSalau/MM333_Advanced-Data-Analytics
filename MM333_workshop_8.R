#Insall Packages
install.packages(c("ez", "lme4", "lmerTest", "performance", "tidyverse"))

#Load them  
library(ez)
library(lme4)
library(lmerTest)
library(performance)
library(tidyverse)

> options(scipen=999)

# Read the "Males" wage panel dataset (Ecdat package) directly from the Rdatasets GitHub repository
raw <- read_csv("https://raw.githubusercontent.com/vincentarelbundock/Rdatasets/master/csv/Ecdat/Males.csv")

# Check the data
raw


# 1 — Frame and prepare the data


# Structure and descriptive statistics
glimpse(raw)
summary(raw)

# How many workers, and how many rows per worker?
n_distinct(raw$nr)
raw %>% count(nr) %>% count(n, name = "workers")

# How many rows per year?
table(raw$year)

# Missing values and duplicate rows
colSums(is.na(raw))
sum(duplicated(raw))

# How many rows have a negative log wage?
sum(raw$wage < 0)

# Keep three years for the repeated measures ANOVA
pay <- raw %>%
  filter(year %in% c(1980, 1983, 1987)) %>%
  # Set up the ID and the time factor
  mutate(nr   = factor(nr),
         year = factor(year))

# Number of rows, and rows per year
nrow(pay)
table(pay$year)

#2 — Wide and Long Data

# Long to wide: one row per worker, one column per year
pay_wide <- pay %>%
  select(nr, year, wage) %>%
  pivot_wider(names_from = year, values_from = wage, names_prefix = "wage_")

pay_wide
dim(pay_wide)

# Wide to long: back to one row per worker per year
pay_long <- pay_wide %>%
  pivot_longer(cols = c(wage_1980, wage_1983, wage_1987),
               names_to = "year",
               values_to = "wage",
               names_prefix = "wage_") %>%
  mutate(year = factor(year, levels = c("1980", "1983", "1987")))

pay_long
dim(pay_long)


#3 — Repeated Measures ANOVA


# Number of workers, mean and standard deviation of log wage by year
pay %>%
  group_by(year) %>%
  summarise(n = n(), mean = mean(wage), sd = sd(wage),
            hourly_wage = exp(mean(wage)))

# Mean log wage by year, with error bars of one standard error
ggplot(pay, aes(x = year, y = wage, group = 1)) +
  stat_summary(fun = mean, geom = "line") +
  stat_summary(fun = mean, geom = "point", size = 3) +
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.1) +
  labs(x = "Year", y = "Mean log hourly wage") +
  theme_minimal()
# Fit the repeated measures ANOVA
model_rm <- ezANOVA(data = pay, dv = wage, wid = nr, within = year,
                    detailed = TRUE)
model_rm



# 4 — Sphericity and Follow-Up Tests

# Which years differ? Paired t-tests with a Bonferroni adjustment
pay <- pay %>% arrange(year, nr)
pairwise.t.test(pay$wage, pay$year, paired = TRUE,
                p.adjust.method = "bonferroni")

# All eight years
pay_all <- raw %>%
  mutate(nr = factor(nr), year = factor(year))

pay_all %>%
  group_by(year) %>%
  summarise(mean = mean(wage))

model_rm_all <- ezANOVA(data = pay_all, dv = wage, wid = nr, within = year)
model_rm_all


#5 — Nested Data: Pay Across Industries


# One year only: one row per worker
y87 <- raw %>%
  filter(year == 1987) %>%
  mutate(industry = factor(industry))

# Number of workers and mean log wage by industry
y87 %>%
  group_by(industry) %>%
  summarise(n = n(), mean = mean(wage)) %>%
  arrange(desc(mean))

# Boxplot of log wage by industry, ordered by the median
ggplot(y87, aes(x = reorder(industry, wage, FUN = median), y = wage)) +
  geom_boxplot() +
  coord_flip() +
  labs(x = "Industry", y = "Log hourly wage (1987)") +
  theme_minimal()

# Null model: no predictors, a random intercept for industry
model_null <- lmer(wage ~ 1 + (1 | industry), data = y87)
summary(model_null)

# Intraclass correlation
icc(model_null)

#6 — Multilevel Model with a Predictor
# Ordinary regression, ignoring industry
model_lm <- lm(wage ~ school, data = y87)
summary(model_lm)

# Multilevel model: schooling as a fixed effect, industry as a random intercept
model_school <- lmer(wage ~ school + (1 | industry), data = y87)
summary(model_school)
icc(model_school)

# Each industry's random intercept
ranef(model_school)

# Adding union membership as a second fixed effect
model_union <- lmer(wage ~ school + union + (1 | industry), data = y87)
summary(model_union)


#7 — Making a Business Decision

# Business assumption: change this to see how the figures change
hours_per_year <- 2000

# Predicted log wage for 12 and 16 years of schooling, in an average industry
average_industry <- tibble(school = c(12, 16))
average_industry <- average_industry %>%
  mutate(log_wage = predict(model_school, newdata = average_industry, re.form = NA),
         hourly_wage = exp(log_wage),
         annual_pay = hourly_wage * hours_per_year)
average_industry

# Predicted log wage for 12 years of schooling, in Finance and in Trade
two_industries <- tibble(school = c(12, 12), industry = c("Finance", "Trade"))
two_industries <- two_industries %>%
  mutate(log_wage = predict(model_school, newdata = two_industries),
         hourly_wage = exp(log_wage),
         annual_pay = hourly_wage * hours_per_year)
two_industries


#8 — Repeated Measures as a Multilevel Model


# Repeated measures as a multilevel model: years nested within workers
model_mlm_rm <- lmer(wage ~ year + (1 | nr), data = pay)
anova(model_mlm_rm)
summary(model_mlm_rm)
icc(model_mlm_rm)

# Remove about a quarter of the 1983 scores at random
set.seed(8)
pay_missing <- pay %>%
  filter(!(year == "1983" & runif(n()) < 0.25))

nrow(pay_missing)
table(pay_missing$year)

# Repeated measures ANOVA with missing data (this gives an error)
try(ezANOVA(data = pay_missing, dv = wage, wid = nr, within = year))

# Keep only workers with all three years
pay_complete <- pay_missing %>%
  group_by(nr) %>%
  filter(n() == 3) %>%
  ungroup() %>%
  droplevels()

n_distinct(pay_complete$nr)
ezANOVA(data = pay_complete, dv = wage, wid = nr, within = year)

# Multilevel model with missing data: uses every available score
model_missing <- lmer(wage ~ year + (1 | nr), data = pay_missing)
anova(model_missing)
summary(model_missing)
ngrps(model_missing)

