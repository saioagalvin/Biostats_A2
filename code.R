# setup ------------------------------------------------------------------------

# packages
library(ggplot2)
library(dplyr)
library(arm)

# load in data
menopause <- read.csv("menopause.csv")

total_subjects <- sum(menopause$n)

# make smoker into a factor
menopause$smoker <- as.factor(menopause$smoker)
levels(menopause$smoker) <- c("No", "Yes")


# eda --------------------------------------------------------------------------

# plotting age against y, colour by smoking
ggplot(menopause, aes(x = age, y = y/n, color = smoker)) +
  geom_point(size = 3) +
  labs(
    title = "Figure 1: Plotting relationship between menopause and age",
    x = "Midpoint of age group",
    y = "Proportion of women who have reached menopause",
    color = "Smoker"
  ) +
  theme_minimal()

# +
#   geom_smooth(method = "lm", aes(fill = factor(smoker)), alpha = 0.2)

# checking for class imbalance
ggplot(menopause, aes(x = age, y = n, fill = smoker)) +
  geom_col(position = "dodge") +
  labs(y = "Number of women", 
       fill = "Smoker",
       title = "Figure 2: Number of women in each age group") +
  theme_minimal()

menopause |>
  group_by(smoker) |>
  summarise(prop = sum(y) / sum(n), total = sum(n))


# age model --------------------------------------------------------------------
model1 <- glm(cbind(y, n - y) ~ age,
              family = binomial(link = "logit"),
              data = menopause)

summary(model1)

# finding OR
exp(model1$coefficients)
exp(confint.default(model1))


# smoker model -----------------------------------------------------------------
model2 <- glm(cbind(y, n - y) ~ smoker,
              family = binomial(link = "logit"),
              data = menopause)

summary(model2)

# finding OR
exp(model2$coefficients)
exp(confint.default(model2))


# additive model ---------------------------------------------------------------
model3 <- glm(cbind(y, n - y) ~ age + smoker,
              family = binomial(link = "logit"),
              data = menopause)

summary(model3)

# finding OR for each risk factor
exp(model3$coefficients)
exp(confint.default(model3))

# testing for confounding

# age
(exp(model3$coefficients)["age"] - exp(model1$coefficients)["age"]) / exp(model3$coefficients)["age"]


# smoker
(exp(model3$coefficients)["smokerYes"] - exp(model2$coefficients)["smokerYes"]) / exp(model3$coefficients)["smokerYes"]


# checking residuals
binnedplot(fitted(model3), 
           residuals(model3, type = "response"), 
           nclass = NULL, 
           xlab = "Expected Values", 
           ylab = "Average residual", 
           main = "Binned residual plot", 
           cex.pts = 0.8, 
           col.pts = 1, 
           col.int = "gray")

par(mfrow = c(1,2))
plot(model3, which = 1)
plot(model3, which = 5)

plot(fitted(model1), residuals(model1, type = "pearson"),
     xlab = "Fitted proportions",
     ylab = "Pearson residuals",
     main = "Pearson residuals vs fitted")
abline(h = 0, lty = 2)
abline(h = c(-2, 2), lty = 2, col = "red")

plot(menopause$age, residuals(model1, type = "pearson"),
     xlab = "Age",
     ylab = "Pearson residuals",
     main = "Pearson residuals vs age")
abline(h = 0, lty = 2)

# scatter plot
ggplot(menopause, aes(x = age, color = smoker)) +
  geom_point(aes(y = y/n), size = 3) +
  geom_line(aes(y = fitted(model3))) +
  labs(
    title = "Figure 3: Fitted additive logistic regression model",
    x = "Midpoint of age group",
    y = "Proportion of women who have reached menopause",
    color = "Smoker"
  ) +
  theme_minimal()

# interaction model ------------------------------------------------------------

model4 <- glm(cbind(y, n - y) ~ age * smoker,
              family = binomial(link = "logit"),
              data = menopause)
summary(model4)

# Compare models formally
# wald test from summary

# log ratio
anova(model1, model2, test = "Chisq")

# balancing model fit and complexity
AIC(model1, model2)
