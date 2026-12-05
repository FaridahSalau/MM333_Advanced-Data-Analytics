#Install Packages
install.packages(c("tidyverse", "janitor", "psych", "effectsize", "broom"))

#Load Packages
library(janitor)
library(psych)
library(effectsize)
library(broom)
library(tidyverse)

#set WD
customers <- read_csv("MM333_customer_marketing.csv", show_col_types = FALSE) |>
  clean_names()

#Inspect and validate data 
customers |> glimpse()
customers |> names()
customers |> summary()
customers |> summarise(
  rows = n(),
  missing_values = sum(is.na(across(everything())))
)

#Check the variable classes:
customers |> summarise(across(everything(), class))

#Check duplicate customer IDs:
customers |>
  count(customer_id) |>
  filter(n > 1)

#Calculate group-wise descriptive statistics:
  customers |>
  group_by(campaign) |>
  summarise(
    n = n(),
    mean_spend = mean(monthly_spend_gbp, na.rm = TRUE),
    sd_spend = sd(monthly_spend_gbp, na.rm = TRUE),
    median_spend = median(monthly_spend_gbp, na.rm = TRUE),
    min_spend = min(monthly_spend_gbp, na.rm = TRUE),
    max_spend = max(monthly_spend_gbp, na.rm = TRUE)
  )


#Visualization 
  ggplot(customers, aes(x = campaign, y = monthly_spend_gbp, fill = campaign)) +
    geom_boxplot(alpha = 0.7, show.legend = FALSE) +
    geom_jitter(width = 0.1, alpha = 0.25, show.legend = FALSE) +
    labs(
      x = "Campaign exposure",
      y = "Monthly spending (£)",
      title = "Monthly spending by campaign exposure"
    ) +
    theme_minimal()
  
  #Inspect distributions 
  ggplot(customers, aes(x = monthly_spend_gbp)) +
    geom_histogram(bins = 20, colour = "white") +
    facet_wrap(~ campaign) +
    theme_minimal()
  
#Use Q-Q Plots 
ggplot(customers, aes(sample = monthly_spend_gbp)) +
    stat_qq() +
    stat_qq_line() +
    facet_wrap(~ campaign) +
    theme_minimal()
  
#Use a formal variance check only as supporting evidence:
    customers |>
    summarise(
      variance_campaign = var(monthly_spend_gbp[campaign == "Campaign"], na.rm = TRUE),
      variance_control = var(monthly_spend_gbp[campaign == "Control"], na.rm = TRUE)
    )
  
  
#No scientific notions 
options(scipen=999)

#Welch’s independent-samples t-test 
    t_test_result <- t.test(
      monthly_spend_gbp ~ campaign,
      data = customers,
      var.equal = FALSE,
      alternative = "two.sided"
    )
    t_test_result
    
  #Calculate a standardised effect size:
    effectsize::cohens_d(
      monthly_spend_gbp ~ campaign,
      data = customers,
      pooled_sd = FALSE
    )
    
#Tidy results 
broom::tidy(t_test_result)

#Mann–Whitney U test
wilcox.test(
  monthly_spend_gbp ~ campaign,
  data = customers,
  exact = FALSE,
  alternative = "two.sided"
)

#Fit a multiple linear regression model predicting monthly spending:
model_1 <- lm(
  monthly_spend_gbp ~ campaign + website_visits + loyalty_status + age,
  data = customers
)
summary(model_1)

#Create a tidy coefficient table:
broom::tidy(model_1, conf.int = TRUE)

#Regression diagnostics
par(mfrow = c(2, 2))
plot(model_1)
par(mfrow = c(1, 1))



