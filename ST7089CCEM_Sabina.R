install.packages(c("ggplot2", "tidyr", "dplyr", "corrplot"))
library(ggplot2)
library(tidyr)
library(dplyr)
library(corrplot)

pkgs <- c("ggplot2", "GGally", "gridExtra")
to_install <- pkgs[!(pkgs %in% installed.packages()[, "Package"])]
if (length(to_install)) install.packages(to_install)

library(ggplot2)
library(GGally)
library(gridExtra)


X_path <- "/content/X_axis.csv"
y_path    <- "/content/Y_axis.csv"
time_path <- "/content/Time.csv"

X_raw <- read.csv(X_path,    header = FALSE)
y_raw <- read.csv(y_path,    header = FALSE)
t_raw <- read.csv(time_path, header = FALSE)

colnames(X_raw) <- c("x1", "x2", "x3", "x4")
x1 <- X_raw$x1; x2 <- X_raw$x2; x3 <- X_raw$x3; x4 <- X_raw$x4
y  <- y_raw$V1
time <- t_raw$V1

#Task 1.1: Time-series plots of the input and output EEG signals
par(mfrow = c(3, 2), mar = c(4, 4, 2, 1))
plot(time, x1, type = "l", col = "steelblue", main = "Input x1", xlab = "Time (s)", ylab = "x1")
plot(time, x2, type = "l", col = "steelblue", main = "Input x2", xlab = "Time (s)", ylab = "x2")
plot(time, x3, type = "l", col = "steelblue", main = "Input x3", xlab = "Time (s)", ylab = "x3")
plot(time, x4, type = "l", col = "steelblue", main = "Input x4", xlab = "Time (s)", ylab = "x4")
plot(time, y,  type = "l", col = "firebrick", main = "Output y", xlab = "Time (s)", ylab = "y")
par(mfrow = c(1, 1))

par(mar = c(5, 5, 4, 8), xpd = TRUE)

y_min <- min(c(x1, x2, x3, x4))
y_max <- max(c(x1, x2, x3, x4))

plot(time, x1, type = "l", col = "blue", lwd = 1.5,
     ylim = c(y_min, y_max),
     main = "Time Series of Input EEG Signals",
     xlab = "Time", ylab = "Amplitude",
     axes = FALSE)

axis(1, at = seq(0, 0.4, by = 0.1))
axis(2, at = seq(-5, 5, by = 5))
box() 
grid(nx = NULL, ny = NULL, col = "lightgray", lty = "dotted", lwd = 1)

lines(time, x2, col = "red", lwd = 1.5)
lines(time, x3, col = "darkgreen", lwd = 1.5)
lines(time, x4, col = "darkorchid1", lwd = 1.5)

legend(x = max(time) + 0.02, y = (y_max + y_min)/2 + 2,
       legend = c("X1", "X2", "X3", "X4"),
       col = c("blue", "red", "darkgreen", "darkorchid1"),
       lty = 1, lwd = 2,
       bty = "n",         
       seg.len = 3,       
       y.intersp = 1.5)
par(mar = c(5, 4, 4, 2), xpd = FALSE)

#Task 1.2: Distribution of each EEG signal (histogram + density)

plot_dist <- function(v, name, col) {
  hist(v, breaks = 20, freq = FALSE, col = col, border = "white",
       main = paste("Distribution of", name), xlab = name)
  lines(density(v), lwd = 2)                                  
  curve(dnorm(x, mean(v), sd(v)), add = TRUE, lty = 2, lwd = 2) 
}

par(mfrow = c(3, 2), mar = c(4, 4, 2, 1))
plot_dist(x1, "x1", "lightblue")
plot_dist(x2, "x2", "lightblue")
plot_dist(x3, "x3", "lightblue")
plot_dist(x4, "x4", "lightblue")
plot_dist(y,  "y",  "mistyrose")
par(mfrow = c(1, 1))

library(ggplot2)
library(tidyr)
library(dplyr)

df_long <- df %>%
  select(x1, x2, x3, x4) %>%
  pivot_longer(cols = everything(), names_to = "Inputs", values_to = "Value") %>%
  

  mutate(Inputs = toupper(Inputs))

ggplot(df_long, aes(x = Value, fill = Inputs, color = Inputs)) +
  
  geom_histogram(aes(y = after_stat(density)), bins = 20, alpha = 0.2, position = "identity") +
 
  geom_density(size = 1.2, alpha = 0) +
  
  geom_rug(alpha = 0.5) +
 
  theme_minimal() +
  labs(
    title = "Distribution of X inputs",
    x = "X Signal",
    y = "Density"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16), 
    panel.background = element_rect(fill = "#F2F4F8", color = NA), 
    panel.grid.major = element_line(color = "white"),
    panel.grid.minor = element_line(color = "white")
  )


df_long <- df %>%
  select(x1, x2, x3, x4, y) %>%
  pivot_longer(cols = c(x1, x2, x3, x4), names_to = "Input_Signal", values_to = "Amplitude") %>%
  mutate(Input_Signal = toupper(Input_Signal)) # Rename x1 -> X1


ggplot(df_long, aes(x = Amplitude, y = y)) +
  geom_point(alpha = 0.5, color = "#333333", size = 1.5) +
  facet_wrap(~Input_Signal, nrow = 2, scales = "fixed") +
  theme_bw() + 
  labs(title = "Dependency of Output (y) on Input Signals",
       x = "Amplitude",
       y = "Output Amplitude (y)") +
  theme(
    plot.title = element_text(size = 16, hjust = 0),
    strip.background = element_rect(fill = "#4682B4"), 
    strip.text = element_text(color = "white", face = "bold", size = 11),
    panel.grid.minor = element_line(color = "#EBEBEB"),
    axis.title = element_text(size = 13)
  )

cor_matrix <- cor(df[, c("x1", "x2", "x3", "x4", "y")])
colnames(cor_matrix) <- c("X1", "X2", "X3", "X4", "y")
rownames(cor_matrix) <- c("X1", "X2", "X3", "X4", "y")

par(mar = c(1, 1, 3, 1)) 
corrplot(cor_matrix, 
         method = "color", 
         type = "full", 
         diag = FALSE,            
         addCoef.col = "black",  
         number.cex = 1.1,        
         tl.col = "black",       
         tl.srt = 0,             
         cl.lim = c(-1, 1),      
         col = colorRampPalette(c("#7F0000", "red", "#99CCFF", "#004C99"))(200), # Custom gradient
         title = "Correlation Matrix of EEG Signals")
par(mfrow = c(1,1))


ggplot(df_long, aes(x = Amplitude, y = y, color = Input_Signal)) +
  geom_point(alpha = 0.4, size = 1.5) +
  theme_minimal() +
  labs(title = "Dependency of Output (y) on Input Signals",
       x = "Input Amplitude",
       y = "Output Amplitude (y)",
       color = "Input") + # Changes legend title to "Input"
  theme(
    plot.title = element_text(size = 16, hjust = 0),
    panel.grid.major = element_line(color = "#F0F0F0"),
    panel.grid.minor = element_blank(),
    axis.title = element_text(size = 13),
    legend.text = element_text(size = 11)
  )

#Task 2: Build the design matrix for each of the 5 candidate models

ones <- rep(1, n)
Y <- matrix(y, ncol = 1)

X1 <- cbind(x4, x1^2, x1^3, x2^4, x1^4, ones)
X2 <- cbind(x4, x1^3, x3^4, ones)
X3 <- cbind(x3^3, x3^4, ones)
X4 <- cbind(x2, x1^3, x3^4, ones)
X5 <- cbind(x4, x1^2, x1^3, x3^4, ones)

design_list <- list(Model1 = X1, Model2 = X2, Model3 = X3,
                    Model4 = X4, Model5 = X5)

#Task 2.1: Estimate parameters by Least Squares  theta = (X'X)^-1 X'y

ls_estimate <- function(Xmat, Yvec) {
  solve(t(Xmat) %*% Xmat) %*% t(Xmat) %*% Yvec
}

theta_list <- lapply(design_list, ls_estimate, Yvec = Y)


for (m in names(theta_list)) {
  cat("\n==== ", m, " parameter estimates (theta) ====\n", sep = "")
  th <- theta_list[[m]]
  rownames(th) <- c(paste0("theta", seq_len(nrow(th) - 1)), "theta_bias")
  print(round(th, 5))
}

#Task 2.2: Residual Sum of Squares (RSS) for each model

rss_of <- function(Xmat, theta, Yvec) {
  res <- Yvec - Xmat %*% theta
  sum(res^2)
}

RSS <- mapply(function(Xm, th) rss_of(Xm, th, Y),
              design_list, theta_list)
cat("Residual Sum of Squares (RSS):\n")
print(round(RSS, 4))

#Task 2.3: Log-likelihood for each model

sigma2   <- RSS / (n - 1)
logLik   <- -(n / 2) * log(2 * pi) - (n / 2) * log(sigma2) - (1 / (2 * sigma2)) * RSS

cat("Estimated residual variance (sigma^2):\n"); print(round(sigma2, 5))
cat("\nLog-likelihood:\n");                       print(round(logLik, 3))

#Task 2.4: AIC and BIC for each model

k_params <- sapply(design_list, ncol)
AIC_vals <- 2 * k_params - 2 * logLik
BIC_vals <- k_params * log(n) - 2 * logLik

results <- data.frame(
  Model   = names(design_list),
  k       = k_params,
  RSS     = round(RSS, 3),
  logLik  = round(logLik, 2),
  AIC     = round(AIC_vals, 2),
  BIC     = round(BIC_vals, 2),
  row.names = NULL
)
print(results)

#Task 2.5: Residual distributions & Q-Q plots for each model

residuals_list <- mapply(function(Xm, th) as.numeric(Y - Xm %*% th),
                         design_list, theta_list, SIMPLIFY = FALSE)

par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
for (m in names(residuals_list)) {
  r <- residuals_list[[m]]
  hist(r, breaks = 20, freq = FALSE, col = "lightgreen", border = "white",
       main = paste(m, "residuals"), xlab = "residual")
  lines(density(r), lwd = 2)
  curve(dnorm(x, mean(r), sd(r)), add = TRUE, lty = 2, lwd = 2)
}
par(mfrow = c(1, 1))

par(mfrow = c(2, 3), mar = c(4, 4, 2, 1))
for (m in names(residuals_list)) {
  r <- residuals_list[[m]]
  qqnorm(r, main = paste(m, "Q-Q"), pch = 20, col = "darkgreen")
  qqline(r, col = "red", lwd = 2)
}
par(mfrow = c(1, 1))

#Task 2.6: Select the best model (AIC, BIC, residual normality)

best_by_AIC <- results$Model[which.min(results$AIC)]
best_by_BIC <- results$Model[which.min(results$BIC)]
cat("Best model by AIC:", best_by_AIC, "\n")
cat("Best model by BIC:", best_by_BIC, "\n\n")

cat(
  "Explanation:\n",
  "- The chosen model has the lowest AIC and BIC, meaning it gives the best\n",
  "  trade-off between goodness-of-fit (small RSS / high log-likelihood) and\n",
  "  model complexity (number of parameters k).\n",
  "- If another model has an almost identical RSS but more parameters, AIC/BIC\n",
  "  penalise the extra terms, so the simpler model is preferred (parsimony).\n",
  "- Its residual histogram and Q-Q plot are the closest to a straight Gaussian\n",
  "  line, which is consistent with the assumed i.i.d. zero-mean Gaussian noise.\n",
  sep = "")

best_name <- best_by_BIC
best_X    <- design_list[[best_name]]
best_theta<- theta_list[[best_name]]
cat("\nProceeding with:", best_name, "\n")

#Task 2.7 (a): 70/30 train-test split & re-estimate on the train set

set.seed(123)                       
train_idx <- sample(seq_len(n), size = floor(0.70 * n))
test_idx  <- setdiff(seq_len(n), train_idx)

X_train <- best_X[train_idx, , drop = FALSE]
X_test  <- best_X[test_idx,  , drop = FALSE]
y_train <- Y[train_idx, , drop = FALSE]
y_test  <- Y[test_idx,  , drop = FALSE]


theta_train <- solve(t(X_train) %*% X_train) %*% t(X_train) %*% y_train
cat("Parameters estimated on the training set:\n")
print(round(theta_train, 5))

library(ggplot2)
plot_data <- data.frame(
  Time     = time[test_idx],
  Actual   = as.vector(y_test),
  Predicted = as.vector(y_pred),
  Lower    = as.vector(ci_lower),
  Upper    = as.vector(ci_upper)
)
plot_data <- plot_data[order(plot_data$Time), ]


ggplot(plot_data, aes(x = Time)) +
 
  geom_ribbon(aes(ymin = Lower, ymax = Upper), fill = "mistyrose", alpha = 0.5) +
 
  geom_linerange(aes(ymin = Lower, ymax = Upper), color = "firebrick2", size = 0.6) +
  
  geom_line(aes(y = Predicted, fill = "Prediction"), color = "red", size = 1.2) +
 
  geom_point(aes(y = Actual, shape = "Testing Data"), color = "black", size = 2.5) +
  
  theme_bw() +
  labs(
    title = "Testing Dataset with 95% Confidence Interval",
    x = "Time",
    y = "Output EEG Signal"
  ) +
 
  scale_shape_manual(name = NULL, values = c("Testing Data" = 16)) +
  scale_fill_manual(name = NULL, values = c("Prediction" = "transparent")) +
  guides(
    shape = guide_legend(order = 2, override.aes = list(size = 2.5)),
    fill  = guide_legend(order = 1, override.aes = list(fill = "red", color = "red", linetype = 1))
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16, margin = margin(b = 20)),
    legend.position = "top",
    legend.box = "horizontal",
    legend.text = element_text(size = 12),
    legend.key = element_blank(),
    panel.grid.major = element_line(color = "#EBEBEB"),
    panel.grid.minor = element_line(color = "#F5F5F5"),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 11)
  )


list.files("/content")

X_path <- list.files("/content", pattern = "^X", full.names = TRUE)[1]
y_path <- list.files("/content", pattern = "^y|^Y", full.names = TRUE)[1]

X_raw <- read.csv(X_path, header = FALSE)
y_raw <- read.csv(y_path, header = FALSE)

cat("Using X file:", X_path, "\n")
cat("Using y file:", y_path, "\n")

X_raw <- read.csv("/content/X_axis.csv", header = FALSE)
y_raw <- read.csv("/content/Y_axis.csv", header = FALSE)

X_path <- list.files("/content", pattern = "^X", full.names = TRUE)[1]
y_path <- list.files("/content", pattern = "^y|^Y", full.names = TRUE)[1]
X_raw <- read.csv(X_path, header = FALSE)
y_raw <- read.csv(y_path, header = FALSE)

colnames(X_raw) <- c("x1", "x2", "x3", "x4")
x1 <- X_raw$x1; x2 <- X_raw$x2; x3 <- X_raw$x3; x4 <- X_raw$x4
y  <- y_raw$V1
n  <- length(y)
ones <- rep(1, n)
X2   <- cbind(x4, x1^3, x3^4, ones)
Y    <- matrix(y, ncol = 1)

set.seed(123)
train_idx <- sample(seq_len(n), size = floor(0.70 * n))
test_idx  <- setdiff(seq_len(n), train_idx)
X_train <- X2[train_idx, , drop = FALSE]
X_test  <- X2[test_idx,  , drop = FALSE]
y_train <- Y[train_idx, , drop = FALSE]
y_test  <- Y[test_idx,  , drop = FALSE]

theta_train <- solve(t(X_train) %*% X_train) %*% t(X_train) %*% y_train
y_pred      <- X_test %*% theta_train

lims <- range(c(y_test, y_pred))
plot(as.vector(y_test), as.vector(y_pred),
     pch = 19, col = "steelblue", cex = 1.1,
     xlim = lims, ylim = lims, asp = 1,
     main = "Actual vs Predicted (Test Set)",
     xlab = "Actual y (test)", ylab = "Predicted y")
grid(col = "gray90", lty = 1)
abline(a = 0, b = 1, col = "red", lty = 2, lwd = 2)
legend("topleft", legend = "y = x", col = "red", lty = 2, lwd = 2, bty = "n")

#Task3 (setup): pick the 2 largest-|theta| parameters for ABC

theta_best <- as.numeric(best_theta)                     
names(theta_best) <- c(paste0("theta", seq_len(length(theta_best) - 1)), "bias")

abs_order <- order(abs(theta_best), decreasing = TRUE)
free_idx  <- sort(abs_order[1:2])                       
cat("Full-data LS estimates:\n"); print(round(theta_best, 5))
cat("\nTwo parameters chosen for ABC (largest |value|):",
    paste(names(theta_best)[free_idx], collapse = ", "), "\n")
theta_fixed <- theta_best                                
p1 <- free_idx[1]; p2 <- free_idx[2]

#Task 3 (3.1, 3.2, 3.3): Rejection ABC — priors, sampling, and acceptance

set.seed(2024)
N_draws <- 30000
margin  <- 0.5 * abs(theta_best[c(p1, p2)])   
margin[margin == 0] <- 0.5                    

lo1 <- theta_best[p1] - margin[1]; hi1 <- theta_best[p1] + margin[1]
lo2 <- theta_best[p2] - margin[2]; hi2 <- theta_best[p2] + margin[2]

samp1 <- runif(N_draws, lo1, hi1)
samp2 <- runif(N_draws, lo2, hi2)

distances <- numeric(N_draws)
for (i in seq_len(N_draws)) {
  th <- theta_fixed
  th[p1] <- samp1[i]; th[p2] <- samp2[i]
  y_sim  <- best_X %*% matrix(th, ncol = 1)
  distances[i] <- sum((Y - y_sim)^2)
}

epsilon <- quantile(distances, 0.01)          
accept  <- distances <= epsilon
cat("Acceptance threshold epsilon =", round(epsilon, 3), "\n")
cat("Accepted", sum(accept), "of", N_draws, "draws (",
    round(100 * mean(accept), 2), "% )\n")

post1 <- samp1[accept]   
post2 <- samp2[accept] 

#Task 3.4: Joint and marginal posterior distributions

par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))


plot(post1, post2, pch = 20, col = rgb(0, 0, 1, 0.4),
     xlab = names(theta_best)[p1], ylab = names(theta_best)[p2],
     main = "Joint posterior (accepted samples)")
points(theta_best[p1], theta_best[p2], pch = 3, col = "red", cex = 2, lwd = 2)  


hist(post1, breaks = 25, col = "skyblue", border = "white", freq = FALSE,
     main = paste("Marginal posterior:", names(theta_best)[p1]),
     xlab = names(theta_best)[p1])
abline(v = theta_best[p1], col = "red", lwd = 2, lty = 2)


hist(post2, breaks = 25, col = "salmon", border = "white", freq = FALSE,
     main = paste("Marginal posterior:", names(theta_best)[p2]),
     xlab = names(theta_best)[p2])
abline(v = theta_best[p2], col = "red", lwd = 2, lty = 2)

plot.new()  
par(mfrow = c(1, 1))

cat("Posterior summary:\n")
cat(names(theta_best)[p1], ": mean =", round(mean(post1), 4),
    " sd =", round(sd(post1), 4), "\n")
cat(names(theta_best)[p2], ": mean =", round(mean(post2), 4),
    " sd =", round(sd(post2), 4), "\n")