# EDA

load("~/STA440-Case-6---Final/REE.RData")
data <- REE

library(tidyverse)
library(ggplot2)
library(dplyr)

data |>
  group_by(ICUorSDU) |>
  summarise(mean_REE = mean(REE), sd_REE = sd(REE))

data |>
  group_by(Obese) |>
  summarise(mean_REE = mean(REE), sd_REE = sd(REE))

data |>
  group_by(Ventilator) |>
  summarise(mean_REE = mean(REE), sd_REE = sd(REE))

data |>
  group_by(ICUorSDU) |>
  summarise(mean_REEperKG = mean(REEperKG), sd_REEperKG = sd(REEperKG))

data |>
  group_by(Obese) |>
  summarise(mean_REEperKG = mean(REEperKG), sd_REEperKG = sd(REEperKG))

data |>
  group_by(Ventilator) |>
  summarise(mean_REEperKG = mean(REEperKG), sd_REEperKG = sd(REEperKG))

hist(data$REE)
hist(data$REEperKG)
boxplot(REE ~ Obese, data=data)
boxplot(REE ~ Ventilator, data=data)
boxplot(REE ~ ICUorSDU, data=data)

boxplot(REEperKG ~ Obese, data=data)
boxplot(REEperKG ~ Ventilator, data=data)
boxplot(REEperKG ~ ICUorSDU, data=data)


ggplot(data, aes(x = Measurement, y = REE, group = ID, color = ID)) +
  geom_line() + geom_point() +
  theme_minimal()

ggplot(data, aes(x = Measurement, y = REE, group = ID, color = ID)) +
  geom_line() + geom_point(size=2) +
  theme_minimal() +
  labs(title = "REE Trajectories by Patient")

ggplot(data, aes(x = Measurement, y = REEperKG, group = ID, color = ID)) +
  geom_line() + geom_point(size=2) +
  theme_minimal() +
  labs(title = "REEperKG Trajectories by Patient")

table(data$Obese, data$Ventilator)
table(data$Obese, data$ICUorSDU)

ggplot(data, aes(x = BMI, y = REE)) +
  geom_point() + geom_smooth(method="lm")

ggplot(data, aes(x = BMI, y = REEperKG)) +
  geom_point() + geom_smooth(method="lm")

lm1 <- lm(REE ~ Obese + Ventilator + ICUorSDU, data=data)
plot(resid(lm1))


data |>
  mutate(Ventilator = ifelse(Ventilator == 1, "Yes Ventilator", "No Ventilator")) |>
  group_by(Ventilator, ICUorSDU) |>
  summarise(n = n()) |>
  tidyr::pivot_wider(names_from = ICUorSDU, values_from = n)


ggplot(data, aes(x = ICUorSDU, fill = factor(Ventilator))) +
  geom_bar(position = "dodge") +
  labs(title = "Ventilator Use by Unit",
       x = "Unit (ICU or SDU)",
       fill = "Ventilator")

data |>
  group_by(ICUorSDU, Ventilator) |>
  summarise(mean_REE = mean(REE), sd_REE = sd(REE), n = n())

data |>
  group_by(ICUorSDU, Ventilator) |>
  summarise(mean_REEperKG = mean(REEperKG), sd_REEperKG = sd(REEperKG), n = n())

lm(REE ~ Obese * Ventilator, data = data) |> summary()


lm(REE ~ Ventilator * ICUorSDU, data = data) |> summary()


ggplot(data, aes(x = Obese, y = REE, color = factor(Ventilator))) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(title = "REE by Obesity and Ventilator Status")

ggplot(data, aes(x = Obese, y = REE, color = ICUorSDU)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(title = "REE by Obesity and Unit")


# model

library(tidyverse)
library(ggplot2)
library(lme4)
library(pbkrtest)
library(lmerTest)
library(knitr)

# Fit models (drop ICUorSDU because it is confounded with Ventilator)
m1 <- lmer(REE ~ Obese + Ventilator + Measurement + (Measurement | ID), data = data)
m0 <- lmer(REE ~ Obese + Ventilator + Measurement + (1 | ID), data = data)

m2 <- lmer(REEperKG ~ Obese + Ventilator + Measurement + (Measurement | ID), data = data)
m3 <- lmer(REEperKG ~ Obese + Ventilator + Measurement + (1 | ID), data = data)

# Model comparison (random effects)
anova(m1, m0)
anova(m2, m3)
ranova(m1)
ranova(m2)

# Model summaries
summary(m1)
summary(m0)
summary(m2)
summary(m3)

# Confidence intervals
confint(m1, parm = "beta_", method = "Wald")
confint(m2, parm = "beta_", method = "Wald")

# Add residuals and fitted values
data <- data 
  mutate(
    resid_m1 = resid(m1),
    fitted_m1 = fitted(m1),
    resid_m2 = resid(m2),
    fitted_m2 = fitted(m2)
  )

# Residual plots
ggplot(data, aes(x = fitted_m1, y = resid_m1)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_smooth(se = FALSE) +
  labs(title = "Residuals vs Fitted - REE Model") +
  theme_minimal()

ggplot(data, aes(x = fitted_m2, y = resid_m2)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_smooth(se = FALSE) +
  labs(title = "Residuals vs Fitted - REEperKG Model") +
  theme_minimal()

# QQ plots
ggplot(data, aes(sample = resid_m1)) + stat_qq() + stat_qq_line(color = "red") + labs(title = "Q-Q Plot: REE Model Residuals") + theme_minimal()
ggplot(data, aes(sample = resid_m2)) + stat_qq() + stat_qq_line(color = "red") + labs(title = "Q-Q Plot: REEperKG Model Residuals") + theme_minimal()

# Residuals by covariates
ggplot(data, aes(x = factor(Obese), y = resid_m1)) + geom_boxplot(fill = "lightblue") + geom_hline(yintercept = 0, linetype = "dashed") + labs(title = "Residuals by Obesity Status - REE") + theme_minimal()
ggplot(data, aes(x = factor(Ventilator), y = resid_m1)) + geom_boxplot(fill = "lightgreen") + geom_hline(yintercept = 0, linetype = "dashed") + labs(title = "Residuals by Ventilator Status - REE") + theme_minimal()
ggplot(data, aes(x = Measurement, y = resid_m1)) + geom_point(aes(color = ID)) + geom_smooth(method = "loess", se = TRUE, color = "black") + geom_hline(yintercept = 0, linetype = "dashed") + labs(title = "Residuals over Time - REE") + theme_minimal()

# Check random effects
re_m1 <- ranef(m1)$ID
re_m1$ID <- rownames(re_m1)
colnames(re_m1) <- c("Intercept", "Slope", "ID")

ggplot(re_m1, aes(sample = Intercept)) + stat_qq() + stat_qq_line(color = "red") + labs(title = "Q-Q Plot: Random Intercepts") + theme_minimal()
ggplot(re_m1, aes(sample = Slope)) + stat_qq() + stat_qq_line(color = "red") + labs(title = "Q-Q Plot: Random Slopes") + theme_minimal()
ggplot(re_m1, aes(x = Intercept, y = Slope, label = ID)) + geom_point(size = 3) + geom_text(vjust = -0.5) + geom_smooth(method = "lm", se = TRUE, color = "blue") + labs(title = "Random Intercepts vs Slopes") + theme_minimal()

# Observed vs fitted plots
ggplot(data, aes(x = Measurement, group = ID)) + geom_point(aes(y = REE), size = 2) + geom_line(aes(y = REE), alpha = 0.5) + geom_line(aes(y = fitted_m1), color = "red", linetype = "dashed") + facet_wrap(~ ID, ncol = 4) + labs(title = "Observed vs Fitted REE by Patient") + theme_minimal()
ggplot(data, aes(x = Measurement, group = ID)) + geom_point(aes(y = REEperKG), size = 2) + geom_line(aes(y = REEperKG), alpha = 0.5) + geom_line(aes(y = fitted_m2), color = "red", linetype = "dashed") + facet_wrap(~ ID, ncol = 4) + labs(title = "Observed vs Fitted REEperKG by Patient") + theme_minimal()

# Outliers
data <- data |> mutate(std_resid_m1 = resid_m1 / sd(resid_m1), std_resid_m2 = resid_m2 / sd(resid_m2))
outliers <- data |> filter(abs(std_resid_m1) > 2)
print(outliers)
ggplot(data, aes(x = fitted_m1, y = std_resid_m1)) + geom_point(aes(color = abs(std_resid_m1) > 2)) + geom_hline(yintercept = c(-2,0,2), linetype = "dashed", color = "red") + geom_text(data = outliers, aes(label = paste0(ID, "-", Measurement)), vjust = -0.5) + labs(title = "Standardized Residuals - REE Model") + theme_minimal()

# Confounding checks
table(data$Measurement, data$Ventilator)
transitions <- data |> group_by(ID) |> summarise(n_obs = n(), n_ICU = sum(ICUorSDU == "ICU"), n_SDU = sum(ICUorSDU == "SDU"), changed_unit = n_distinct(ICUorSDU) > 1)
print(transitions)

# Variance components and ICC
as.data.frame(VarCorr(m1))
as.data.frame(VarCorr(m2))
var_int <- VarCorr(m1)$ID[1]
var_res <- attr(VarCorr(m1), "sc")^2
ICC <- var_int / (var_int + var_res)
ICC

# Model comparison table
model_comparison <- tibble(
  Model = c("m1: REE, random slope", "m0: REE, random intercept", "m2: REEperKG, random slope", "m3: REEperKG, random intercept"),
  AIC = c(AIC(m1), AIC(m0), AIC(m2), AIC(m3)),
  BIC = c(BIC(m1), BIC(m0), BIC(m2), BIC(m3)),
  LogLik = c(logLik(m1), logLik(m0), logLik(m2), logLik(m3))
)
model_comparison

# Key findings summary
key_findings <- tibble(
  Model = c("REE (m0)", "REEperKG (m3)"),
  Obese = c(round(fixef(m0)["Obese1"], 1), round(fixef(m3)["Obese1"], 2)),
  Ventilator = c(round(fixef(m0)["Ventilator1"], 1), round(fixef(m3)["Ventilator1"], 2)),
  Measurement = c(round(fixef(m0)["Measurement"], 1), round(fixef(m3)["Measurement"], 2))
)
key_findings