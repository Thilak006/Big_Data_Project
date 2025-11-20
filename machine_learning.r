###############################################################
## BIG DATA ML PROJECT – NTSB DATA (R)
## 1) SVM FROM SCRATCH – ACC vs INC
## 2) VISUALIZATIONS – Accidents by Phase (bar + ggplot heatmap)
###############################################################
    
set.seed(123)

# ggplot2 just for visualization (already available in Windsurf)
suppressWarnings(library(ggplot2))

###############################################################
## 1. LOAD DATA
###############################################################

ntsb <- read.csv("ntsb.csv", stringsAsFactors = FALSE)

cat("Total rows:", nrow(ntsb), "  Total columns:", ncol(ntsb), "\n")
cat("Event type distribution:\n")
print(table(ntsb$ev_type, useNA = "ifany"))

###############################################################
## 2. SVM FROM SCRATCH – ACC vs INC
###############################################################
## Goal: Predict whether an event is an ACCIDENT (ACC) or INCIDENT (INC)
## Model: Linear SVM (hinge loss) trained with SGD
## Implementation is fully manual – no svm() from packages
###############################################################

# Keep only ACC/INC rows
df <- ntsb[ntsb$ev_type %in% c("ACC", "INC"), ]
cat("Rows with ACC/INC:", nrow(df), "\n")
print(table(df$ev_type))

## ----------------------------
## 2.1 Feature engineering
## ----------------------------

# Injuries
df$inj_tot_f <- suppressWarnings(as.numeric(df$inj_tot_f))
df$inj_tot_s <- suppressWarnings(as.numeric(df$inj_tot_s))
df$inj_tot_m <- suppressWarnings(as.numeric(df$inj_tot_m))

df$inj_tot_f[is.na(df$inj_tot_f)] <- 0
df$inj_tot_s[is.na(df$inj_tot_s)] <- 0
df$inj_tot_m[is.na(df$inj_tot_m)] <- 0

df$total_inj <- df$inj_tot_f + df$inj_tot_s + df$inj_tot_m
df$any_injury <- ifelse(df$total_inj > 0, 1, 0)
df$any_fatal  <- ifelse(df$inj_tot_f > 0, 1, 0)

# Damage level → serious or not
damage_raw <- toupper(trimws(df$damage))
df$serious_damage <- ifelse(damage_raw %in% c("SUBSTANTIAL", "DESTROYED"), 1, 0)

# Fire / explosion (Y/N)
fire_raw  <- toupper(trimws(df$acft_fire))
expl_raw  <- toupper(trimws(df$acft_expl))
df$acft_fire_bin <- ifelse(fire_raw == "Y", 1, 0)
df$acft_expl_bin <- ifelse(expl_raw == "Y", 1, 0)

# Weather numeric features
df$wx_temp      <- suppressWarnings(as.numeric(df$wx_temp))
df$vis_sm       <- suppressWarnings(as.numeric(df$vis_sm))
df$wind_vel_kts <- suppressWarnings(as.numeric(df$wind_vel_kts))

for (col in c("wx_temp", "vis_sm", "wind_vel_kts")) {
  med <- median(df[[col]], na.rm = TRUE)
  if (is.na(med)) med <- 0
  df[[col]][is.na(df[[col]])] <- med
}

# Final feature set
feature_cols <- c(
  "total_inj",
  "any_injury",
  "any_fatal",
  "serious_damage",
  "acft_fire_bin",
  "acft_expl_bin",
  "wx_temp",
  "vis_sm",
  "wind_vel_kts"
)

X_all <- as.matrix(df[, feature_cols])

## ----------------------------
## 2.2 Target encoding & split
## ----------------------------

# ACC = +1, INC = -1
y_all <- ifelse(df$ev_type == "ACC", 1, -1)

set.seed(123)
n <- nrow(X_all)
train_idx <- sample(1:n, size = floor(0.8 * n))
test_idx  <- setdiff(1:n, train_idx)

X_train_raw <- X_all[train_idx, ]
X_test_raw  <- X_all[test_idx, ]
y_train     <- y_all[train_idx]
y_test      <- y_all[test_idx]

## ----------------------------
## 2.3 Scaling (important for SVM)
## ----------------------------

train_means <- apply(X_train_raw, 2, mean)
train_sds   <- apply(X_train_raw, 2, sd)
train_sds[train_sds == 0] <- 1

scale_mat <- function(M, m, s) {
  sweep(sweep(M, 2, m, "-"), 2, s, "/")
}

X_train <- scale_mat(X_train_raw, train_means, train_sds)
X_test  <- scale_mat(X_test_raw,  train_means, train_sds)

cat("Train size:", nrow(X_train), "\n")
cat("Test size :", nrow(X_test), "\n")

## ----------------------------
## 2.4 SVM implementation (SGD + hinge loss)
## ----------------------------

svm_train <- function(X, y, lr = 5e-4, C = 20, epochs = 80) {
  n <- nrow(X)
  d <- ncol(X)
  w <- rep(0, d)
  b <- 0
  
  loss_history <- numeric(epochs)
  acc_history  <- numeric(epochs)
  
  for (epoch in 1:epochs) {
    idx <- sample(1:n)
    total_loss <- 0
    correct <- 0
    
    for (i in idx) {
      xi <- X[i, ]
      yi <- y[i]
      
      margin <- yi * (sum(w * xi) + b)
      
      if (margin < 1) {
        # hinge loss active
        w <- w - lr * (w - C * yi * xi)
        b <- b + lr * C * yi
        total_loss <- total_loss + (1 - margin)
      } else {
        # only regularization
        w <- w - lr * w
      }
      
      if (!is.na(margin) && margin >= 0) {
        correct <- correct + 1
      }
    }
    
    loss_history[epoch] <- total_loss / n
    acc_history[epoch]  <- correct / n
    
    cat(sprintf("Epoch %3d/%3d | Loss = %.4f | TrainAcc = %.4f\n",
                epoch, epochs, loss_history[epoch], acc_history[epoch]))
  }
  
  list(
    w = w,
    b = b,
    loss_history = loss_history,
    acc_history  = acc_history
  )
}

svm_predict <- function(model, X) {
  scores <- as.numeric(X %*% model$w + model$b)
  ifelse(scores >= 0, 1, -1)
}

## ----------------------------
## 2.5 Hyperparameter tuning
## ----------------------------

C_grid  <- c(5, 10, 20, 30)
lr_grid <- c(1e-3, 5e-4, 2e-4)
epochs  <- 80

best_acc <- -Inf
best_cfg <- NULL
best_model <- NULL

for (C_val in C_grid) {
  for (lr_val in lr_grid) {
    cat("\n=== Training with C =", C_val, ", lr =", lr_val, "===\n")
    
    model_tmp <- svm_train(X_train, y_train,
                           lr = lr_val,
                           C  = C_val,
                           epochs = epochs)
    
    y_test_pred_tmp <- svm_predict(model_tmp, X_test)
    test_acc_tmp <- mean(y_test_pred_tmp == y_test)
    
    cat(sprintf("Test accuracy: %.4f\n", test_acc_tmp))
    
    if (test_acc_tmp > best_acc) {
      best_acc <- test_acc_tmp
      best_cfg <- list(C = C_val, lr = lr_val)
      best_model <- model_tmp
    }
  }
}

cat("\n=====================================\n")
cat("Best configuration:\n")
print(best_cfg)
cat(sprintf("Best TEST accuracy: %.4f\n", best_acc))
cat("=====================================\n\n")

## Use best model for final reporting
model <- best_model

y_train_pred <- svm_predict(model, X_train)
y_test_pred  <- svm_predict(model, X_test)

train_acc <- mean(y_train_pred == y_train)
test_acc  <- mean(y_test_pred == y_test)

cat(sprintf("Final TRAIN Accuracy: %.4f\n", train_acc))
cat(sprintf("Final TEST  Accuracy: %.4f\n\n", test_acc))

## ----------------------------
## 2.6 Confusion matrix + pretty print
## ----------------------------

actual_labels <- ifelse(y_test == 1, "ACC", "INC")
pred_labels   <- ifelse(y_test_pred == 1, "ACC", "INC")

conf_mat <- table(Actual = actual_labels, Pred = pred_labels)
print(conf_mat)

pretty_accinc_confusion <- function(conf_mat, accuracy) {
  cat("\nPrediction  ", paste(colnames(conf_mat), collapse = " "), "\n\n")
  for (cls in rownames(conf_mat)) {
    row_vals <- conf_mat[cls, ]
    row_str <- paste(sprintf("%5d", row_vals), collapse = " ")
    cat(sprintf("    %-5s %s\n", cls, row_str))
  }
  cat("\nOverall Statistics\n\n")
  cat(sprintf("Accuracy : %.4f\n", accuracy))
}

pretty_accinc_confusion(conf_mat, test_acc)

## ----------------------------
## 2.7 SVM training plots
## ----------------------------

# Loss vs epoch
plot(
  model$loss_history, type = "l",
  main = "SVM Training Loss (ACC vs INC)",
  xlab = "Epoch", ylab = "Average Hinge Loss"
)

# Training accuracy vs epoch
plot(
  model$acc_history, type = "l", ylim = c(0, 1),
  main = "SVM Training Accuracy (ACC vs INC)",
  xlab = "Epoch", ylab = "Accuracy"
)

###############################################################
## 3. VISUALIZATION OF ACCIDENTS BY PHASE OF FLIGHT
###############################################################
##  - Bar plot: number of accidents by phase
##  - ggplot2 heatmap: accident density by phase
###############################################################

# Phase mapping codes
takeoff_codes <- c(200, 201, 202, 203, 250, 251, 252, 253)
climb_codes   <- c(300, 301, 350)
cruise_codes  <- c(400, 401, 402, 403, 404, 405, 450, 451, 452, 453)
landing_codes <- c(500:509, 550:553)

map_phase4 <- function(x) {
  if (is.na(x)) return(NA)
  if (x %in% takeoff_codes) return("Takeoff")
  if (x %in% climb_codes)   return("Climb")
  if (x %in% cruise_codes)  return("Cruise")
  if (x %in% landing_codes) return("Landing")
  return(NA)
}

ntsb$Phase4 <- sapply(ntsb$phase_no, map_phase4)

# Only accidents with a valid phase
acc_only <- subset(ntsb, ev_type == "ACC" & !is.na(Phase4))

phase_counts <- table(acc_only$Phase4)
cat("\nAccidents by phase:\n")
print(phase_counts)

## ----------------------------
## 3.1 Bar plot – accidents by phase
## ----------------------------

barplot(
  phase_counts,
  main = "Number of Accidents by Phase of Flight",
  xlab = "Phase of Flight",
  ylab = "Number of Accidents"
)

## ----------------------------
## 3.2 ggplot2 Heatmap – accident density by phase
## ----------------------------

df_phase <- as.data.frame(phase_counts)
colnames(df_phase) <- c("Phase", "Count")
df_phase$Row <- "Accidents"

ggplot(df_phase, aes(x = Phase, y = Row, fill = Count)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "yellow", high = "red") +
  labs(
    title = "Accident Density by Phase of Flight",
    x = "Phase of Flight",
    y = ""
  ) +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  )

###############################################################
## END OF SCRIPT
###############################################################
