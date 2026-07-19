rm(list = ls())

library(readr)
library(dplyr)
library(ggplot2)
library(reshape2)
library(gridExtra)
library(tidyr)
library(corrplot)
library(ggExtra)

#Task 1
X_df <- read_csv("/Users/rubintimilsina/Desktop/R programming/X_1673241366257 (1)-c6b83bdb-2fb5-4944-b87e-3203e2222d2f.csv")
time_df <- read_csv("/Users/rubintimilsina/Desktop/R programming/time_1673241270748 (1)-549e0952-120a-462f-a862-a7086235e7d0.csv")
y_df <- read_csv("/Users/rubintimilsina/Desktop/R programming/y_1673241374123 (1)-e8e307ca-a0d8-4cc7-b964-1f80a54a54bc.csv")

colnames(time_df) <- "time"
colnames(X_df) <- c("X1","X2","X3","X4")
colnames(y_df) <- "y"

df <- cbind(time_df, X_df, y_df)
n <- nrow(df)
head(df)

str(df)
summary(df)
colSums(is.na(df))
sum(duplicated(df))

#Task 1.1
layout(matrix(c(1, 2), nrow = 1), widths = c(4, 1))
par(mar = c(5, 5, 4, 1))

plot(df$time, df$X1, type = "l", col = "blue", lwd = 2,
     ylim = range(df[, c("X1","X2","X3","X4")]),
     xlab = "Time", ylab = "Amplitude", main = "Time Series of Input EEG Signals")
lines(df$time, df$X2, col = "red", lwd = 2)
lines(df$time, df$X3, col = "darkgreen", lwd = 2)
lines(df$time, df$X4, col = "purple", lwd = 2)
grid()

par(mar = c(5, 0, 4, 2))
plot.new()
legend("center", legend = c("X1", "X2", "X3", "X4"),
       col = c("blue", "red", "darkgreen", "purple"), lwd = 2, bty = "n", cex = 1.2)

layout(1)
par(mar = c(5, 4, 4, 2) + 0.1, xpd = FALSE)

par(mfrow = c(4,1), mar = c(4,4,2,1))
plot(df$time, df$X1, type = "l", col = "blue", xlab = "Time", ylab = "Amplitude", main = "Time Series of X1")
grid()
plot(df$time, df$X2, type = "l", col = "red", xlab = "Time", ylab = "Amplitude", main = "Time Series of X2")
grid()
plot(df$time, df$X3, type = "l", col = "darkgreen", xlab = "Time", ylab = "Amplitude", main = "Time Series of X3")
grid()
plot(df$time, df$X4, type = "l", col = "purple", xlab = "Time", ylab = "Amplitude", main = "Time Series of X4")
grid()
par(mfrow = c(1,1))

df1 <- df[, c("time", "y")]
head(df1)

plot(df$time, df$y, type = "l", col = "red", lwd = 2,
     xlab = "Time (seconds)", ylab = "EEG Amplitude", main = "Output EEG Signal (Y) Over Time")
grid()

#Task 1.2
df_long <- melt(df[, c("X1", "X2", "X3", "X4")], variable.name = "Inputs", value.name = "Signal")

density_data <- df_long %>%
  group_by(Inputs) %>%
  do(data.frame(x = density(.$Signal, from = -10, to = 10)$x,
                y = density(.$Signal, from = -10, to = 10)$y)) %>%
  group_by(x) %>%
  mutate(y_stacked = cumsum(y))

ggplot(df_long, aes(x = Signal, fill = Inputs, colour = Inputs)) +
  geom_histogram(aes(y = after_stat(density)), bins = 18, alpha = 0.4, position = "stack", colour = NA) +
  geom_line(data = density_data, aes(x = x, y = y_stacked, colour = Inputs), linewidth = 1) +
  geom_rug(sides = "b", alpha = 0.5, length = unit(0.02, "npc")) +
  scale_fill_manual(values = c("X1" = "#F8766D", "X2" = "#7CAE00", "X3" = "#00BFC4", "X4" = "#C77CFF")) +
  scale_colour_manual(values = c("X1" = "#F8766D", "X2" = "#7CAE00", "X3" = "#00BFC4", "X4" = "#C77CFF")) +
  labs(title = "Distribution of X inputs", x = "X Signal", y = "Density") +
  theme_minimal(base_size = 16) +
  theme(plot.title = element_text(hjust = 0.5, size = 20),
        panel.background = element_rect(fill = "#EAF0F8", colour = NA))

signals_df <- df %>% select(X1, X2, X3, X4) %>%
  pivot_longer(cols = everything(), names_to = "signal", values_to = "amplitude")

ggplot(signals_df, aes(x = amplitude)) +
  geom_histogram(aes(y = ..density..), bins = 10, fill = "steelblue", color = "black", alpha = 0.8) +
  geom_density(color = "black", size = 0.5) +
  facet_wrap(~signal, ncol = 2) +
  labs(title = "Distribution of Input Signals", x = "Amplitude", y = "Density") +
  theme_minimal()

ggplot(df, aes(x = y)) +
  geom_histogram(aes(y = ..density..), bins = 30, fill = "#e53935", color = "black", alpha = 0.45, size = 0.5) +
  geom_density(color = "#e53935", size = 1) +
  geom_rug(alpha = 0.15) +
  labs(title = "Distribution of Output EEG Signal (y)", x = "Output EEG Signal (y)", y = "Density") +
  theme_dark() +
  theme(panel.grid.major = element_line(color = "white", size = 0.1, alpha = 0.3))

#Task 1.3
cor_matrix <- cor(df[, c('X1', 'X2', 'X3', 'X4', 'y')])
corrplot(cor_matrix, method = "color", type = "full", addCoef.col = "black",
         tl.col = "black", diag = FALSE, title = "Correlation Matrix of EEG Signals", mar = c(0,0,1,0))

ggplot(df, aes(x = X1, y = y)) +
  geom_point(aes(color = "X1"), alpha = 0.5, size = 1) +
  geom_point(aes(x = X2, y = y, color = "X2"), alpha = 0.5, size = 1) +
  geom_point(aes(x = X3, y = y, color = "X3"), alpha = 0.5, size = 1) +
  geom_point(aes(x = X4, y = y, color = "X4"), alpha = 0.5, size = 1) +
  labs(title = "Dependency of Output (y) on Input Signals", x = "Input Amplitude", y = "Output Amplitude (y)", color = "Input") +
  theme_minimal()

df_long <- df %>%
  pivot_longer(cols = all_of(c('X1', 'X2', 'X3', 'X4')), names_to = "input_signal", values_to = "amplitude")

ggplot(df_long, aes(x = amplitude, y = y)) +
  geom_point(alpha = 0.5, size = 1) +
  facet_wrap(~input_signal, ncol = 2) +
  labs(title = "Dependency of Output (y) on Input Signals", x = "Amplitude", y = "Output Amplitude (y)") +
  theme_light() +
  theme(strip.background = element_rect(fill = "steelblue"))

#Task 2.1
generateModel1 <- function(df) {
  ones <- matrix(1, nrow(df), 1)
  cbind(df$X4, df$X1^2, df$X1^3, df$X2^4, df$X1^4, ones)
}
generateModel2 <- function(df) {
  ones <- matrix(1, nrow(df), 1)
  cbind(df$X4, df$X1^3, df$X3^4, ones)
}
generateModel3 <- function(df) {
  ones <- matrix(1, nrow(df), 1)
  cbind(df$X3^3, df$X3^4, ones)
}
generateModel4 <- function(df) {
  ones <- matrix(1, nrow(df), 1)
  cbind(df$X2, df$X1^3, df$X3^4, ones)
}
generateModel5 <- function(df) {
  ones <- matrix(1, nrow(df), 1)
  cbind(df$X4, df$X1^2, df$X1^3, df$X3^4, ones)
}

Model1 <- generateModel1(df)
Model2 <- generateModel2(df)
Model3 <- generateModel3(df)
Model4 <- generateModel4(df)
Model5 <- generateModel5(df)

thetaHat <- function(model, y) solve(t(model) %*% model) %*% t(model) %*% y

theta_Model1 <- thetaHat(Model1, df$y)
theta_Model2 <- thetaHat(Model2, df$y)
theta_Model3 <- thetaHat(Model3, df$y)
theta_Model4 <- thetaHat(Model4, df$y)
theta_Model5 <- thetaHat(Model5, df$y)

yHat_Model1 <- Model1 %*% theta_Model1
yHat_Model2 <- Model2 %*% theta_Model2
yHat_Model3 <- Model3 %*% theta_Model3
yHat_Model4 <- Model4 %*% theta_Model4
yHat_Model5 <- Model5 %*% theta_Model5

theta_Model1
head(yHat_Model1)
theta_Model2
head(yHat_Model2)
theta_Model3
head(yHat_Model3)
theta_Model4
head(yHat_Model4)
theta_Model5
head(yHat_Model5)

#Task 2.2
calculateRSS <- function(y, yHat) sum((y - yHat)^2)

RSS_Model1 <- calculateRSS(df$y, yHat_Model1)
RSS_Model2 <- calculateRSS(df$y, yHat_Model2)
RSS_Model3 <- calculateRSS(df$y, yHat_Model3)
RSS_Model4 <- calculateRSS(df$y, yHat_Model4)
RSS_Model5 <- calculateRSS(df$y, yHat_Model5)

RSS_Vector <- c(RSS_Model1, RSS_Model2, RSS_Model3, RSS_Model4, RSS_Model5)
print(RSS_Vector)

RSS_Table <- data.frame(Model = c("Model 1","Model 2","Model 3","Model 4","Model 5"), RSS = RSS_Vector)
RSS_Table

#Task 2.3
calculateLogLikelihood <- function(y, yHat) {
  n <- length(y)
  residuals <- y - yHat
  RSS <- sum(residuals^2)
  Variance <- RSS / (n - 1)
  LogLikelihood <- -(n/2) * log(2 * pi) - (n/2) * log(Variance) - RSS / (2 * Variance)
  list(Variance = Variance, LogLikelihood = LogLikelihood)
}

Model1_Result <- calculateLogLikelihood(df$y, yHat_Model1)
Model2_Result <- calculateLogLikelihood(df$y, yHat_Model2)
Model3_Result <- calculateLogLikelihood(df$y, yHat_Model3)
Model4_Result <- calculateLogLikelihood(df$y, yHat_Model4)
Model5_Result <- calculateLogLikelihood(df$y, yHat_Model5)

LogLikelihood_Table <- data.frame(
  Model = c("Model 1","Model 2","Model 3","Model 4","Model 5"),
  Variance = c(Model1_Result$Variance, Model2_Result$Variance, Model3_Result$Variance,
               Model4_Result$Variance, Model5_Result$Variance),
  LogLikelihood = c(Model1_Result$LogLikelihood, Model2_Result$LogLikelihood, Model3_Result$LogLikelihood,
                     Model4_Result$LogLikelihood, Model5_Result$LogLikelihood)
)
print(LogLikelihood_Table)

#Task 2.4
calculateAIC <- function(logLikelihood, k) (2 * k) - (2 * logLikelihood)

AIC_Model1 <- calculateAIC(Model1_Result$LogLikelihood, ncol(Model1))
AIC_Model2 <- calculateAIC(Model2_Result$LogLikelihood, ncol(Model2))
AIC_Model3 <- calculateAIC(Model3_Result$LogLikelihood, ncol(Model3))
AIC_Model4 <- calculateAIC(Model4_Result$LogLikelihood, ncol(Model4))
AIC_Model5 <- calculateAIC(Model5_Result$LogLikelihood, ncol(Model5))

AIC_Table <- data.frame(Model = c("Model 1","Model 2","Model 3","Model 4","Model 5"),
                         AIC = c(AIC_Model1, AIC_Model2, AIC_Model3, AIC_Model4, AIC_Model5))
AIC_Table

calculateBIC <- function(logLikelihood, k, n) (k * log(n)) - (2 * logLikelihood)

BIC_Model1 <- calculateBIC(Model1_Result$LogLikelihood, ncol(Model1), n)
BIC_Model2 <- calculateBIC(Model2_Result$LogLikelihood, ncol(Model2), n)
BIC_Model3 <- calculateBIC(Model3_Result$LogLikelihood, ncol(Model3), n)
BIC_Model4 <- calculateBIC(Model4_Result$LogLikelihood, ncol(Model4), n)
BIC_Model5 <- calculateBIC(Model5_Result$LogLikelihood, ncol(Model5), n)

BIC_Table <- data.frame(Model = c("Model 1","Model 2","Model 3","Model 4","Model 5"),
                         BIC = c(BIC_Model1, BIC_Model2, BIC_Model3, BIC_Model4, BIC_Model5))
print(BIC_Table)

#Task 2.5
Residual_Model1 <- df$y - yHat_Model1
qqnorm(Residual_Model1, main = "Q-Q Plot of Model 1 Residuals", xlab = "Theoretical Quantiles",
       ylab = "Sample Quantiles", pch = 19, col = "steelblue")
qqline(Residual_Model1, col = "red", lwd = 2)

Residual_Model2 <- df$y - yHat_Model2
qqnorm(Residual_Model2, main = "Q-Q Plot of Model 2 Residuals", xlab = "Theoretical Quantiles",
       ylab = "Sample Quantiles", pch = 19, col = "darkgreen")
qqline(Residual_Model2, col = "red", lwd = 2)

Residual_Model3 <- df$y - yHat_Model3
qqnorm(Residual_Model3, main = "Q-Q Plot of Model 3 Residuals", xlab = "Theoretical Quantiles",
       ylab = "Sample Quantiles", pch = 19, col = "purple")
qqline(Residual_Model3, col = "red", lwd = 2)

Residual_Model4 <- df$y - yHat_Model4
qqnorm(Residual_Model4, main = "Q-Q Plot of Model 4 Residuals", xlab = "Theoretical Quantiles",
       ylab = "Sample Quantiles", pch = 19, col = "orange")
qqline(Residual_Model4, col = "red", lwd = 2)

Residual_Model5 <- df$y - yHat_Model5
qqnorm(Residual_Model5, main = "Q-Q Plot of Model 5 Residuals", xlab = "Theoretical Quantiles",
       ylab = "Sample Quantiles", pch = 19, col = "brown")
qqline(Residual_Model5, col = "red", lwd = 2)

#Task 2.6
Model_Summary <- data.frame(
  Models = c("Model 1","Model 2","Model 3","Model 4","Model 5"),
  RSS = c(RSS_Model1, RSS_Model2, RSS_Model3, RSS_Model4, RSS_Model5),
  AIC = c(AIC_Model1, AIC_Model2, AIC_Model3, AIC_Model4, AIC_Model5),
  BIC = c(BIC_Model1, BIC_Model2, BIC_Model3, BIC_Model4, BIC_Model5),
  Likelihood = c(Model1_Result$LogLikelihood, Model2_Result$LogLikelihood, Model3_Result$LogLikelihood,
                 Model4_Result$LogLikelihood, Model5_Result$LogLikelihood)
)

Model_Summary$RSS <- round(Model_Summary$RSS, 6)
Model_Summary$AIC <- round(Model_Summary$AIC, 4)
Model_Summary$BIC <- round(Model_Summary$BIC, 4)
Model_Summary$Likelihood <- round(Model_Summary$Likelihood, 5)
print(Model_Summary)

#Task 2.7
set.seed(100)
train_index <- sample(1:n, size = round(0.70 * n))
train_df <- df[train_index, ]
test_df  <- df[-train_index, ]

X_train <- generateModel2(train_df)
X_test <- generateModel2(test_df)

theta_train <- thetaHat(X_train, train_df$y)
print(theta_train)

y_train_hat <- X_train %*% theta_train
y_test_hat <- X_test %*% theta_train

train_residuals <- train_df$y - y_train_hat
sigma2 <- sum(train_residuals^2) / (nrow(train_df) - ncol(X_train))
XtX_inv <- solve(t(X_train) %*% X_train)
t_value <- qt(0.975, df = nrow(train_df) - ncol(X_train))

train_lower <- numeric(nrow(train_df))
train_upper <- numeric(nrow(train_df))
for (i in 1:nrow(train_df)) {
  x <- matrix(X_train[i,], nrow = 1)
  se <- sqrt(sigma2 * (1 + x %*% XtX_inv %*% t(x)))
  train_lower[i] <- y_train_hat[i] - t_value * se
  train_upper[i] <- y_train_hat[i] + t_value * se
}

test_lower <- numeric(nrow(test_df))
test_upper <- numeric(nrow(test_df))
for (i in 1:nrow(test_df)) {
  x <- matrix(X_test[i,], nrow = 1)
  se <- sqrt(sigma2 * (1 + x %*% XtX_inv %*% t(x)))
  test_lower[i] <- y_test_hat[i] - t_value * se
  test_upper[i] <- y_test_hat[i] + t_value * se
}

TrainPlot <- data.frame(Time = train_df$time, Actual = train_df$y, Predicted = as.vector(y_train_hat),
                         Lower = train_lower, Upper = train_upper)
TrainPlot <- TrainPlot[order(TrainPlot$Time), ]

TestPlot <- data.frame(Time = test_df$time, Actual = test_df$y, Predicted = as.vector(y_test_hat),
                        Lower = test_lower, Upper = test_upper)
TestPlot <- TestPlot[order(TestPlot$Time), ]

Prediction_Table <- data.frame(Actual = TestPlot$Actual, Predicted = TestPlot$Predicted,
                                Lower95 = TestPlot$Lower, Upper95 = TestPlot$Upper)
print(head(Prediction_Table))

ggplot(TrainPlot, aes(Time)) +
  geom_ribbon(aes(ymin = Lower, ymax = Upper), fill = "pink", alpha = 0.35) +
  geom_line(aes(y = Predicted, colour = "Prediction"), linewidth = 1) +
  geom_point(aes(y = Actual, colour = "Training Data"), size = 2) +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), colour = "red", width = 0.001) +
  scale_colour_manual(values = c("Training Data" = "black", "Prediction" = "red")) +
  labs(title = "Training Dataset with 95% Confidence Interval", x = "Time", y = "Output EEG Signal", colour = "") +
  theme_bw(base_size = 14) +
  theme(legend.position = "top", plot.title = element_text(hjust = 0.5, face = "bold"))

ggplot(TestPlot, aes(Time)) +
  geom_ribbon(aes(ymin = Lower, ymax = Upper), fill = "pink", alpha = 0.35) +
  geom_line(aes(y = Predicted, colour = "Prediction"), linewidth = 1) +
  geom_point(aes(y = Actual, colour = "Testing Data"), size = 2) +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), colour = "red", width = 0.001) +
  scale_colour_manual(values = c("Testing Data" = "black", "Prediction" = "red")) +
  labs(title = "Testing Dataset with 95% Confidence Interval", x = "Time", y = "Output EEG Signal", colour = "") +
  theme_bw(base_size = 14) +
  theme(legend.position = "top", plot.title = element_text(hjust = 0.5, face = "bold"))

head(Prediction_Table, 5)

#Task 3.1
theta_Model2

parameter_names <- c("theta1_X4", "theta2_X1_3", "theta3_X3_4", "theta_bias")
theta_table <- data.frame(Parameter = parameter_names, Estimate = as.vector(theta_Model2),
                           Absolute = abs(as.vector(theta_Model2)))
print(theta_table)

theta_sorted <- theta_table[order(-theta_table$Absolute), ]
print(theta_sorted)

theta1_hat <- theta_sorted$Estimate[1]
theta2_hat <- theta_sorted$Estimate[2]
cat("Selected Parameter 1 =", theta_sorted$Parameter[1], "\n")
cat("Selected Parameter 2 =", theta_sorted$Parameter[2], "\n")

#Task 3.2
set.seed(100)
N <- 50000
prior_theta1 <- runif(N, theta1_hat - 0.05, theta1_hat + 0.05)
prior_theta2 <- runif(N, theta2_hat - 0.05, theta2_hat + 0.05)

par(mfrow = c(1,2))
hist(prior_theta1, breaks = 40, probability = TRUE, col = "skyblue", border = "white",
     main = "Uniform Prior of Parameter 1", xlab = theta_sorted$Parameter[1])
hist(prior_theta2, breaks = 40, probability = TRUE, col = "orange", border = "white",
     main = "Uniform Prior of Parameter 2", xlab = theta_sorted$Parameter[2])
par(mfrow = c(1,1))

#Task 3.3
Model2 <- generateModel2(df)
fixed_theta <- as.vector(theta_Model2)
RSS_ABC <- numeric(N)

for (i in 1:N) {
  theta <- fixed_theta
  theta[1] <- prior_theta1[i]
  theta[2] <- prior_theta2[i]
  y_sim <- Model2 %*% theta
  RSS_ABC[i] <- sum((df$y - y_sim)^2)
}

epsilon <- quantile(RSS_ABC, 0.05)
accepted <- RSS_ABC <= epsilon

#Task 3.4
posterior_theta1 <- prior_theta1[accepted]
posterior_theta2 <- prior_theta2[accepted]
cat("Accepted Samples =", length(posterior_theta1), "\n")

par(mfrow = c(1,2))
hist(posterior_theta1, probability = TRUE, breaks = 35, col = "lightblue", border = "white",
     main = paste("Posterior of", theta_sorted$Parameter[1]), xlab = theta_sorted$Parameter[1])
lines(density(posterior_theta1), col = "blue", lwd = 2)
abline(v = theta1_hat, col = "red", lwd = 2, lty = 2)

hist(posterior_theta2, probability = TRUE, breaks = 35, col = "pink", border = "white",
     main = paste("Posterior of", theta_sorted$Parameter[2]), xlab = theta_sorted$Parameter[2])
lines(density(posterior_theta2), col = "red", lwd = 2)
abline(v = theta2_hat, col = "blue", lwd = 2, lty = 2)
par(mfrow = c(1,1))

#Task 3.5
posterior_df <- data.frame(Theta1 = posterior_theta1, Theta2 = posterior_theta2)

p <- ggplot(posterior_df, aes(x = Theta1, y = Theta2)) +
  geom_point(colour = "blue", alpha = 0.35, size = 1) +
  geom_vline(xintercept = theta1_hat, colour = "red", linetype = "dashed", linewidth = 0.8) +
  geom_hline(yintercept = theta2_hat, colour = "red", linetype = "dashed", linewidth = 0.8) +
  labs(title = "Joint and Marginal Posterior Distribution (Rejection ABC)",
       x = theta_sorted$Parameter[1], y = theta_sorted$Parameter[2]) +
  theme_bw(base_size = 13) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
        panel.grid.major = element_line(colour = "grey90"))

ggMarginal(p, type = "histogram", bins = 35, fill = "steelblue", colour = "black")

#Task 3.6
Posterior_Correlation <- cor(posterior_theta1, posterior_theta2)
cat("\nPosterior Correlation =", Posterior_Correlation, "\n")

#Task 3.7
Posterior_Summary <- data.frame(
  Parameter = c(theta_sorted$Parameter[1], theta_sorted$Parameter[2]),
  Posterior_Mean = c(mean(posterior_theta1), mean(posterior_theta2)),
  Posterior_SD = c(sd(posterior_theta1), sd(posterior_theta2)),
  Lower95 = c(quantile(posterior_theta1, 0.025), quantile(posterior_theta2, 0.025)),
  Upper95 = c(quantile(posterior_theta1, 0.975), quantile(posterior_theta2, 0.975)),
  LS_Estimate = c(theta1_hat, theta2_hat)
)
Posterior_Summary[, 2:6] <- round(Posterior_Summary[, 2:6], 5)

cat("\nPosterior Summary Statistics\n\n")