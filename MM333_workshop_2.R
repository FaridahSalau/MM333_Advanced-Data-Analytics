#Instillation of packages
install.packages(c("tidyverse", "broom", "effectsize", "rstatix", "car", "FSA"))

#Load them 
library(broom)
library(effectsize)
library(rstatix)
library(car)
library(FSA)
library(tidyverse)

#import Packages 
campaigns <- read_csv("MM333_week2_campaigns.csv", show_col_types = FALSE) |>
  mutate(channel = factor(channel, levels = c("Email", "Social", "In-store")))

productivity <- read_csv("MM333_week2_productivity_paired.csv", show_col_types = FALSE)

#Inspect and Validate Data 
glimpse(campaigns)
summary(campaigns)
count(campaigns, channel)

campaigns %>%
  summarise(
    n = n(),
    missing_values = sum(is.na(pick(everything()))),
    duplicated_ids = n() - n_distinct(observation_id)
  )

glimpse(productivity)
summary(productivity)

#Filtering 2 groups
two_channels <- campaigns %>%
  filter(channel %in% c("Email", "Social")) %>%
  droplevels()

#Descriptive statistics and visualisation 
two_channels %>%
  group_by(channel) %>%
  summarise(
    n = n(),
    mean_sales = mean(sales_revenue_gbp),
    sd_sales = sd(sales_revenue_gbp),
    median_sales = median(sales_revenue_gbp),
    .groups = "drop"
  )

ggplot(two_channels, aes(x = channel, y = sales_revenue_gbp, fill = channel)) +
  geom_boxplot(alpha = 0.6, show.legend = FALSE) +
  geom_jitter(width = 0.1, alpha = 0.35, show.legend = FALSE) +
  labs(x = "Marketing channel", y = "Sales revenue (£)") +
  theme_minimal()

#the Shapiro-Wilk test for each group
by(two_channels$sales_revenue_gbp, two_channels$channel, shapiro.test)

#Q-Q plots with 95% confidence
library(car)
par(mfrow = c(1, 2))

qqPlot(
  two_channels$sales_revenue_gbp[two_channels$channel == "Email"],
  envelope = 0.95,
  main = "Email",
  xlab = "Theoretical Quantiles",
  ylab = "Sales Revenue (£)"
)

qqPlot(
  two_channels$sales_revenue_gbp[two_channels$channel == "Social"],
  envelope = 0.95,
  main = "Social",
  xlab = "Theoretical Quantiles",
  ylab = "Sales Revenue (£)"
)
par(mfrow = c(1, 1))

#Levene’s test
leveneTest(
  sales_revenue_gbp ~ channel, 
  data = two_channels)

#Indpendent T test 
independent_t <- t.test(
  sales_revenue_gbp ~ channel,
  data = two_channels,
  var.equal = TRUE,
  alternative = "two.sided"
)

independent_t
broom::tidy(independent_t)

#Effect Size
effectsize::cohens_d(
  sales_revenue_gbp ~ channel,
  data = two_channels,
  pooled_sd = FALSE
)

#Confidence interval plot : the mean sales revenue for Email and Social campaigns, with 95% confidence intervals as error bars.
two_channels %>%
  ggplot(aes(x = channel, y = sales_revenue_gbp, fill = channel)) +
  stat_summary(
    fun = mean,
    geom = "col",
    width = 0.6
  ) +
  stat_summary(
    fun.data = mean_cl_normal,
    geom = "errorbar",
    width = 0.2
  ) +
  labs(
    title = "Mean Sales Revenue by Marketing Channel",
    x = "Marketing Channel",
    y = "Mean Sales Revenue (£)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
